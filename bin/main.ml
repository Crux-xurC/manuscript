(* manuscript <project root> <table.jsonl> [--work DIR] [--timeout SECONDS]
   manuscript --llvm <record.jsonl> [--work DIR]
   Prints one JSON object a line for every call row of Chicomecoatl's table (OCaml, bisect_ppx), or for every
   row of a recorded C pass of Xipe Totec (LLVM's source coverage, written while the rows were evaluated). *)

let () =
  let work = ref "" and timeout = ref 10.0 and pos = ref [] and llvm = ref "" and source_root = ref "" in
  let spec =
    [
      ("--work", Arg.Set_string work, "DIR  keep the instrumented copy and the coverage files in DIR (must not exist)");
      ("--timeout", Arg.Set_float timeout, "SECONDS  per row (default 10)");
      ("--llvm", Arg.Set_string llvm, "RECORD  the rows of a recorded C pass of Xipe Totec, by LLVM's coverage");
      ("--source-root", Arg.Set_string source_root, "DIR  with --llvm: the regions of the files under DIR (default: the record's project)");
    ]
  in
  let usage = "manuscript <project root> <table.jsonl> [--work DIR] [--timeout SECONDS]\n       manuscript --llvm <record.jsonl> [--source-root DIR] [--work DIR]" in
  Arg.parse spec (fun a -> pos := a :: !pos) usage;
  match List.rev !pos with
  | [] when !llvm <> "" -> (
      let keep = !work <> "" in
      let work = if keep then (Sys.mkdir !work 0o755; !work) else Filename.temp_dir "manuscript" "" in
      let source_root = if !source_root = "" then None else Some !source_root in
      let result = Manuscript.Llvm.run ?source_root ~record:!llvm ~work () in
      if not keep then ignore (Sys.command ("rm -rf " ^ Filename.quote work));
      match result with
      | Ok lines -> List.iter (fun j -> print_endline (Yojson.Safe.to_string j)) lines
      | Error e -> prerr_endline ("manuscript: " ^ e); exit 1)
  | [ root; table ] -> (
      let keep = !work <> "" in
      let work = if keep then (Sys.mkdir !work 0o755; !work) else Filename.temp_dir "manuscript" "" in
      let result = Manuscript.run ~root ~table ~work ~timeout:!timeout in
      if not keep then ignore (Sys.command ("rm -rf " ^ Filename.quote work));
      match result with
      | Ok lines -> List.iter (fun j -> print_endline (Yojson.Safe.to_string j)) lines
      | Error e -> prerr_endline ("manuscript: " ^ e); exit 1)
  | _ -> prerr_endline ("usage: " ^ usage); exit 2
