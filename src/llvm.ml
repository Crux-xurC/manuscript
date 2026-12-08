(* The C ABI side: LLVM's source coverage of the rows Xipe Totec evaluated.

   Nothing is run again here. Xipe Totec's C adapter builds the target into
   one shared library with LLVM's coverage, and its seam (embody.c.fsx)
   writes each row's counters to <dir>/rows/<call id>.profraw while the row
   is evaluated -- also when ecdysis evaluates the rows a death left, from
   the same kept directory. A recorded evaluation (xipe eval --record)
   keeps that directory; its record names it (the `pass` line's `kept`).
   For each row: llvm-profdata merge, then llvm-cov export over the
   library, and the code regions of the project's own files. *)

type region = {
  func : string;  (* the function, a static one without LLVM's "<file>:" prefix *)
  line_start : int;
  col_start : int;
  line_end : int;
  col_end : int;  (* exclusive, as llvm-cov gives it *)
  count : int;
}

type file = { source : string; (* relative to the project *) regions : region list (* by position *) }

let str k j = match Yojson.Safe.Util.member k j with `String s -> Some s | _ -> None

(* "calc.c:helper" -> "helper" (LLVM's name of a static function) *)
let plain_name name = match String.rindex_opt name ':' with Some i -> String.sub name (i + 1) (String.length name - i - 1) | None -> name

(* The code regions (kind 0) of `export` (llvm-cov export's JSON) in files under `root`, by file. Regions of
   other files -- embody's hooks, system headers -- are left out; a region in a macro is kept where the macro
   is written. *)
(* llvm-cov writes a count it computes from other counters as an unsigned 64-bit sum: on code split by
   LLVM's code extractor it breaks into values past OCaml's int (INT64_MAX and the like), which Yojson gives
   as `Intlit`. Such a count is given as max_int (4611686018427387903): a reader takes it as broken
   (Chicomecoatl's record R38). *)
let int_or_max = function `Intlit _ -> max_int | j -> Yojson.Safe.Util.to_int j

let regions ~root (export : Yojson.Safe.t) : file list =
  let open Yojson.Safe.Util in
  let prefix = if String.ends_with ~suffix:"/" root then root else root ^ "/" in
  let functions = export |> member "data" |> to_list |> List.concat_map (fun d -> d |> member "functions" |> to_list) in
  let found =
    List.concat_map
      (fun f ->
        let name = plain_name (f |> member "name" |> to_string) in
        let files = f |> member "filenames" |> to_list |> List.map to_string |> Array.of_list in
        f |> member "regions" |> to_list
        |> List.filter_map (fun r ->
               match List.map int_or_max (to_list r) with
               | ls :: cs :: le :: ce :: count :: file_id :: _expanded :: 0 :: _
                 when file_id < Array.length files && String.starts_with ~prefix files.(file_id) ->
                   let source = String.sub files.(file_id) (String.length prefix) (String.length files.(file_id) - String.length prefix) in
                   Some (source, { func = name; line_start = ls; col_start = cs; line_end = le; col_end = ce; count })
               | _ -> None))
      functions
  in
  let sources = List.sort_uniq compare (List.map fst found) in
  List.map
    (fun source ->
      let rs = List.filter_map (fun (s, r) -> if s = source then Some r else None) found in
      let key r = (r.line_start, r.col_start, r.line_end, r.col_end, r.func, r.count) in
      { source; regions = List.sort_uniq (fun a b -> compare (key a) (key b)) rs })
    sources

(* byte offset of (line, column), both from 1, in `text` *)
let offset text line col =
  let rec go i l = if l = line then i + col - 1 else match String.index_from_opt text i '\n' with Some j -> go (j + 1) (l + 1) | None -> String.length text in
  go 0 1

let json_of_files ~root files : Yojson.Safe.t =
  `List
    (List.map
       (fun f ->
         let text = try In_channel.with_open_bin (Filename.concat root f.source) In_channel.input_all with Sys_error _ -> "" in
         `Assoc
           [
             ("source", `String f.source);
             ( "regions",
               `List
                 (List.map
                    (fun r ->
                      `Assoc
                        [
                          ("function", `String r.func);
                          ("start", `List [ `Int r.line_start; `Int r.col_start ]);
                          ("end", `List [ `Int r.line_end; `Int r.col_end ]);
                          ("offset", `Int (offset text r.line_start r.col_start));
                          ("end_offset", `Int (offset text r.line_end r.col_end));
                          ("count", `Int r.count);
                        ])
                    f.regions) );
           ])
       files)

(* ------------------------------------------------------------ the record *)

type record = { project : string; dir : string (* the kept directory with lib.so and rows/ *); calls : (string * string) list (* call id, how it ended in Xipe Totec's pass *) }

let read_record path : (record, string) result =
  let lines = In_channel.with_open_text path In_channel.input_lines |> List.filter (fun l -> String.trim l <> "") |> List.map Yojson.Safe.from_string in
  let typed t = List.filter (fun j -> str "type" j = Some t) lines in
  match typed "pass" with
  | [] -> Error (path ^ ": no pass line (not a Xipe Totec evaluation record)")
  | pass :: _ -> (
      let kept = match Yojson.Safe.Util.member "kept" pass with `List l -> List.filter_map (function `String s -> Some s | _ -> None) l | _ -> [] in
      match List.find_opt (fun d -> Sys.file_exists (Filename.concat d "lib.so") && Sys.file_exists (Filename.concat d "rows")) kept with
      | None -> Error (path ^ ": no kept directory with lib.so and rows/ (a C pass of xipe eval --record, its directories not yet discarded)")
      | Some dir ->
          let results = List.filter_map (fun j -> match (str "call" j, str "outcome" j) with Some c, Some o -> Some (c, o) | _ -> None) (typed "result") in
          let calls = List.filter_map (fun j -> Option.map (fun c -> (c, Option.value ~default:"not_run" (List.assoc_opt c results))) (str "call" j)) (typed "entry") in
          Ok { project = Option.value ~default:"" (str "project" pass); dir; calls })

(* stdout of argv, or why it failed *)
let capture argv =
  let ic = Unix.open_process_args_in argv.(0) argv in
  let out = In_channel.input_all ic in
  match Unix.close_process_in ic with Unix.WEXITED 0 -> Ok out | _ -> Error (String.concat " " (Array.to_list argv) ^ " failed")

let row_coverage ~work ~root ~(record : record) call : (file list, string) result =
  let profraw = Filename.concat (Filename.concat record.dir "rows") (call ^ ".profraw") in
  let profdata = Filename.concat work (call ^ ".profdata") in
  match capture [| "llvm-profdata"; "merge"; "-sparse"; "-o"; profdata; profraw |] with
  | Error e -> Error e
  | Ok _ -> (
      match capture [| "llvm-cov"; "export"; "-instr-profile"; profdata; Filename.concat record.dir "lib.so" |] with
      | Error e -> Error e
      | Ok out -> Ok (regions ~root (Yojson.Safe.from_string out)))

(* One JSON object per row the record planned: "recorded" with its regions, or "no_coverage" with why (the row
   did not finish a call: it ended the REPL, or was not run). The regions are those of the files under
   `source_root` (default: the record's project); a project of lowered functions (derivative's) names the
   original project's files, so it is read with the original project as its source root. *)
let run ?source_root ~record ~work () : (Yojson.Safe.t list, string) result =
  match read_record record with
  | Error e -> Error e
  | Ok r ->
      let root = Option.value ~default:r.project source_root in
      Ok
        (List.map
           (fun (call, ended) ->
             let base = [ ("call", `String call) ] in
             if Sys.file_exists (Filename.concat (Filename.concat r.dir "rows") (call ^ ".profraw")) then
               match row_coverage ~work ~root ~record:r call with
               | Ok files -> `Assoc (base @ [ ("outcome", `String "recorded"); ("coverage", json_of_files ~root files) ])
               | Error e -> `Assoc (base @ [ ("outcome", `String "no_coverage"); ("detail", `String e) ])
             else
               `Assoc (base @ [ ("outcome", `String "no_coverage"); ("detail", `String ("no profile written: the call did not finish (Xipe Totec's pass: " ^ ended ^ ")")) ]))
           r.calls)
