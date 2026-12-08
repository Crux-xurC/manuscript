(* bisect_ppx's .coverage files (BISECT-COVERAGE-4):
     BISECT-COVERAGE-4 <files> then, per file,
     <name length> <name> <points> <offset>... <counts> <count>...
   Offsets are characters from the file's start; the points are not in
   order. A count of 0 is a point the run did not pass. *)

type file = { source : string; points : (int * int) list (* offset, count; by offset *) }

exception Bad of string

let parse (s : string) : file list =
  let n = String.length s and pos = ref 0 in
  let skip () = while !pos < n && (s.[!pos] = ' ' || s.[!pos] = '\n') do incr pos done in
  let token () =
    skip ();
    let start = !pos in
    while !pos < n && s.[!pos] <> ' ' && s.[!pos] <> '\n' do incr pos done;
    if !pos = start then raise (Bad "unexpected end");
    String.sub s start (!pos - start)
  in
  let int () = match int_of_string_opt (token ()) with Some i -> i | None -> raise (Bad "not a number") in
  if token () <> "BISECT-COVERAGE-4" then raise (Bad "not a BISECT-COVERAGE-4 file");
  let files = int () in
  List.init files (fun _ ->
      let len = int () in
      skip ();
      if !pos + len > n then raise (Bad "short file name");
      let source = String.sub s !pos len in
      pos := !pos + len;
      let offsets = List.init (int ()) (fun _ -> int ()) in
      let counts = List.init (int ()) (fun _ -> int ()) in
      if List.length offsets <> List.length counts then raise (Bad "points and counts differ");
      { source; points = List.sort compare (List.combine offsets counts) })
