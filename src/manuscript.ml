(* manuscript: runs each calc row in its own process, in an instrumented
   copy of the target, and records which coverage points the row passed.

   The target project is never written to: it is copied to a work
   directory, its libraries get bisect_ppx's instrumentation there, and a
   harness executable is added that calls one row's function by the row's
   id and compares the result with the row's recorded value (by `=`, as
   Xipe Totec judges `repr=exact`). *)

module Sexp = Sexp
module Coverage = Coverage
module Llvm = Llvm

(* ---------------------------------------------------------------- rows *)

type row = { id : string; modname : string; fname : string; args : string list; result : string }

type planned = Run of row | Skip of string * string (* call id, reason *)

let str k j = match Yojson.Safe.Util.member k j with `String s -> Some s | _ -> None

let read_jsonl path =
  In_channel.with_open_text path In_channel.input_all
  |> String.split_on_char '\n'
  |> List.filter (fun l -> String.trim l <> "")
  |> List.map Yojson.Safe.from_string

let ref_open = "\xe2\x9f\xa6" (* ⟦ *)
let ref_close = "\xe2\x9f\xa7" (* ⟧ *)

let find_sub s sub from =
  let n = String.length s and m = String.length sub in
  let rec go i = if i + m > n then None else if String.sub s i m = sub then Some i else go (i + 1) in
  go from

(* ⟦id⟧ in an argument becomes the referenced row's result, when that row
   is exact; otherwise the row cannot run. *)
let resolve_refs exact arg =
  let rec go acc from =
    match find_sub arg ref_open from with
    | None -> Ok (acc ^ String.sub arg from (String.length arg - from))
    | Some i -> (
        let j0 = i + String.length ref_open in
        match find_sub arg ref_close j0 with
        | None -> Error "an unclosed reference"
        | Some j -> (
            let id = String.sub arg j0 (j - j0) in
            match Hashtbl.find_opt exact id with
            | Some v -> go (acc ^ String.sub arg from (i - from) ^ "(" ^ v ^ ")") (j + String.length ref_close)
            | None -> Error ("refers to " ^ id ^ ", which is not an exact row")))
  in
  go "" 0

(* The rows of Chicomecoatl's table that can run: a function marked pure by
   a person (and not changed since), with its compiled module known
   (crevice), and a row evaluated ok with an exact result. *)
let plan (table : Yojson.Safe.t list) : planned list =
  let nodes = Hashtbl.create 16 and exact = Hashtbl.create 16 in
  List.iter
    (fun j ->
      match (str "type" j, str "id" j) with
      | Some "node", Some id -> Hashtbl.replace nodes id j
      | Some "call", Some id when str "state" j = Some "ok" && str "repr" j = Some "exact" -> (
          match str "result" j with Some r -> Hashtbl.replace exact id r | None -> ())
      | _ -> ())
    table;
  List.filter_map
    (fun j ->
      match (str "type" j, str "id" j) with
      | Some "call", Some id -> (
          let skip why = Some (Skip (id, why)) in
          let node = Option.bind (str "node" j) (Hashtbl.find_opt nodes) in
          match node with
          | None -> skip "its function is not in the table"
          | Some node -> (
              match (str "effect" node, str "effect_source" node, str "compiled_module" node, str "name" node) with
              | e, _, _, _ when e <> Some "pure" -> skip "its function is not marked pure"
              | _, Some "changed", _, _ -> skip "its function changed since it was marked pure"
              | _, _, None, _ -> skip "its function has no compiled module (run crevice and come leveling)"
              | _, _, _, None -> skip "its function has no name"
              | _, _, Some modname, Some fname -> (
                  if str "state" j <> Some "ok" then skip "it was not evaluated ok"
                  else if str "repr" j <> Some "exact" then skip "its result is not exact"
                  else
                    let args =
                      match Yojson.Safe.Util.member "args" j with
                      | `List l -> List.filter_map (function `String s -> Some s | _ -> None) l
                      | _ -> []
                    in
                    let resolved = List.map (resolve_refs exact) args in
                    match List.find_map (function Error e -> Some e | Ok _ -> None) resolved with
                    | Some e -> skip e
                    | None ->
                        let args = List.map Result.get_ok resolved in
                        Some (Run { id; modname; fname; args; result = Option.get (str "result" j) }))))
      | _ -> None)
    table

(* ------------------------------------------------------------ the copy *)

let harness_dir = "manuscript_harness"

let rec copy_tree src dst =
  Sys.mkdir dst 0o755;
  Array.iter
    (fun entry ->
      if not (List.mem entry [ "_build"; "_opam"; ".git" ]) then
        let s = Filename.concat src entry and d = Filename.concat dst entry in
        if Sys.is_directory s then copy_tree s d
        else
          let text = In_channel.with_open_bin s In_channel.input_all in
          Out_channel.with_open_bin d (fun oc -> Out_channel.output_string oc text))
    (Sys.readdir src)

let rec dune_files dir =
  Array.to_list (Sys.readdir dir)
  |> List.concat_map (fun e ->
         let p = Filename.concat dir e in
         if Sys.is_directory p then dune_files p else if e = "dune" then [ p ] else [])

let instrumentation = Sexp.(List [ Atom "instrumentation"; List [ Atom "backend"; Atom "bisect_ppx" ] ])

(* Give every library of a dune file bisect_ppx's instrumentation; return
   the libraries' names. *)
let instrument_file path =
  let stanzas = Sexp.parse (In_channel.with_open_text path In_channel.input_all) in
  let names = ref [] in
  let stanzas =
    List.map
      (function
        | Sexp.List (Sexp.Atom "library" :: fields) as st ->
            (match Sexp.field "name" st with Some [ Sexp.Atom n ] -> names := n :: !names | _ -> ());
            if Sexp.field "instrumentation" st <> None then st
            else Sexp.List ((Sexp.Atom "library" :: fields) @ [ instrumentation ])
        | st -> st)
      stanzas
  in
  Out_channel.with_open_text path (fun oc ->
      List.iter (fun st -> Out_channel.output_string oc (Sexp.to_string st ^ "\n")) stanzas);
  List.rev !names

let dune_lang_ok root =
  let p = Filename.concat root "dune-project" in
  if not (Sys.file_exists p) then Error "no dune-project at the root"
  else
    match
      List.find_map
        (function Sexp.List [ Sexp.Atom "lang"; Sexp.Atom "dune"; Sexp.Atom v ] -> Some v | _ -> None)
        (Sexp.parse (In_channel.with_open_text p In_channel.input_all))
    with
    | None -> Error "dune-project has no (lang dune …)"
    | Some v -> (
        match String.split_on_char '.' v with
        | [ a; b ] when (int_of_string a, int_of_string b) >= (2, 7) -> Ok ()
        | _ -> Error ("dune " ^ v ^ " is older than 2.7, which instrumentation needs"))

let call_expr r =
  let f = r.modname ^ "." ^ r.fname in
  match r.args with [] -> f | args -> f ^ " " ^ String.concat " " (List.map (fun a -> "(" ^ a ^ ")") args)

let harness_source rows =
  let b = Buffer.create 1024 in
  Buffer.add_string b
    "(* Written by manuscript: one branch per calc row. Exit 0: the same value as the row's; 3: a different one. *)\n";
  Buffer.add_string b "let check got expected = exit (if Stdlib.( = ) got expected then 0 else 3)\n\n";
  Buffer.add_string b "let () =\n  match Sys.argv.(1) with\n";
  List.iter
    (fun r -> Buffer.add_string b (Printf.sprintf "  | %S -> check (%s) (%s)\n" r.id (call_expr r) r.result))
    rows;
  Buffer.add_string b "  | _ -> exit 4\n";
  Buffer.contents b

(* Copy the target into work/target, instrument it, add the harness, build. *)
let prepare ~root ~work rows =
  let ( let* ) = Result.bind in
  let* () = dune_lang_ok root in
  if Sys.file_exists (Filename.concat root harness_dir) then
    Error ("the target already has a directory " ^ harness_dir)
  else
    let target = Filename.concat work "target" in
    copy_tree root target;
    let libs = List.concat_map instrument_file (dune_files target) in
    if libs = [] then Error "the target has no library to instrument"
    else
      let h = Filename.concat target harness_dir in
      Sys.mkdir h 0o755;
      Out_channel.with_open_text (Filename.concat h "dune") (fun oc ->
          Printf.fprintf oc "(executable (name harness) (libraries %s))\n" (String.concat " " libs));
      Out_channel.with_open_text (Filename.concat h "harness.ml") (fun oc ->
          Out_channel.output_string oc (harness_source rows));
      let log = Filename.concat work "build.log" in
      let cmd =
        Printf.sprintf "cd %s && dune build --root . --instrument-with bisect_ppx ./%s/harness.exe > %s 2>&1"
          (Filename.quote target) harness_dir (Filename.quote log)
      in
      if Sys.command cmd = 0 then Ok (Filename.concat target ("_build/default/" ^ harness_dir ^ "/harness.exe"))
      else Error ("the instrumented build failed:\n" ^ In_channel.with_open_text log In_channel.input_all)

(* ------------------------------------------------------------- running *)

type outcome = Same | Different | Raised of string | Exited of int | Signaled of int | Timeout

let run_row ~exe ~covdir ~timeout r =
  let prefix = Filename.concat covdir r.id in
  let err = prefix ^ ".stderr" in
  let env = Array.append [| "BISECT_FILE=" ^ prefix |] (Unix.environment ()) in
  let devnull = Unix.openfile "/dev/null" [ Unix.O_RDWR ] 0 in
  let errfd = Unix.openfile err [ Unix.O_WRONLY; Unix.O_CREAT; Unix.O_TRUNC ] 0o644 in
  let pid = Unix.create_process_env exe [| exe; r.id |] env devnull devnull errfd in
  Unix.close devnull;
  Unix.close errfd;
  let deadline = Unix.gettimeofday () +. timeout in
  let rec wait () =
    match Unix.waitpid [ Unix.WNOHANG ] pid with
    | 0, _ when Unix.gettimeofday () > deadline ->
        Unix.kill pid Sys.sigkill;
        ignore (Unix.waitpid [] pid);
        Timeout
    | 0, _ -> Unix.sleepf 0.005; wait ()
    | _, Unix.WEXITED 0 -> Same
    | _, Unix.WEXITED 3 -> Different
    | _, Unix.WEXITED 2 ->
        let msg = In_channel.with_open_text err In_channel.input_all |> String.trim in
        Raised msg
    | _, Unix.WEXITED n -> Exited n
    | _, (Unix.WSIGNALED s | Unix.WSTOPPED s) -> Signaled s
  in
  let outcome = wait () in
  let base = Filename.basename prefix in
  let files =
    Sys.readdir covdir |> Array.to_list
    |> List.filter (fun f ->
           String.starts_with ~prefix:base f && Filename.check_suffix f ".coverage"
           && String.length f > String.length base
           && f.[String.length base] <> '.')
    |> List.sort compare
  in
  let coverage =
    List.concat_map (fun f -> Coverage.parse (In_channel.with_open_bin (Filename.concat covdir f) In_channel.input_all)) files
  in
  (outcome, coverage)

let json_of_outcome = function
  | Same -> [ ("outcome", `String "same") ]
  | Different -> [ ("outcome", `String "different") ]
  | Raised m -> [ ("outcome", `String "raised"); ("detail", `String m) ]
  | Exited n -> [ ("outcome", `String "exited"); ("detail", `String (string_of_int n)) ]
  | Signaled s -> [ ("outcome", `String "signaled"); ("detail", `String (string_of_int s)) ]
  | Timeout -> [ ("outcome", `String "timeout") ]

let json_of_coverage files : Yojson.Safe.t =
  `List
    (List.map
       (fun (f : Coverage.file) ->
         `Assoc
           [
             ("source", `String f.source);
             ("points", `List (List.map (fun (o, c) -> `Assoc [ ("offset", `Int o); ("count", `Int c) ]) f.points));
           ])
       files)

(* The whole of it: one JSON object per call row of the table. *)
let run ~root ~table ~work ~timeout =
  let planned = plan (read_jsonl table) in
  let rows = List.filter_map (function Run r -> Some r | Skip _ -> None) planned in
  let skipped id why : Yojson.Safe.t = `Assoc [ ("call", `String id); ("outcome", `String "skipped"); ("detail", `String why) ] in
  if rows = [] then Ok (List.map (function Skip (id, why) -> skipped id why | Run _ -> assert false) planned)
  else
    match prepare ~root ~work rows with
    | Error e -> Error e
    | Ok exe ->
        let covdir = Filename.concat work "coverage" in
        Sys.mkdir covdir 0o755;
        Ok
          (List.map
             (function
               | Skip (id, why) -> skipped id why
               | Run r ->
                   let outcome, coverage = run_row ~exe ~covdir ~timeout r in
                   `Assoc ((("call", `String r.id) :: json_of_outcome outcome) @ [ ("coverage", json_of_coverage coverage) ]))
             planned)
