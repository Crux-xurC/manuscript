open Manuscript

let failures = ref 0
let check what expected got =
  if expected <> got then (
    incr failures;
    Printf.eprintf "FAIL %s\n  expected: %s\n  got:      %s\n" what expected got)

(* dune files: comments dropped, instrumentation added once, names collected *)
let () =
  let src = "; a comment\n(library\n (name sample) ; trailing\n (libraries str))\n#;(ignored)\n(executable (name main))\n" in
  let st = Sexp.parse src in
  check "parsed" "(library (name sample) (libraries str)) | (executable (name main))"
    (String.concat " | " (List.map Sexp.to_string st));
  let quoted = Sexp.parse {|(rule (action (echo "a ) b")))|} in
  check "quoted strings kept" {|(rule (action (echo "a ) b")))|} (String.concat "" (List.map Sexp.to_string quoted));
  let dir = Filename.temp_dir "mstest" "" in
  let path = Filename.concat dir "dune" in
  Out_channel.with_open_text path (fun oc -> output_string oc src);
  let names = instrument_file path in
  check "library names" "sample" (String.concat "," names);
  let again = instrument_file path in
  check "names again" "sample" (String.concat "," again);
  check "instrumented once"
    "(library (name sample) (libraries str) (instrumentation (backend bisect_ppx)))\n(executable (name main))\n"
    (In_channel.with_open_text path In_channel.input_all)

(* bisect's coverage files *)
let () =
  let files = Coverage.parse "BISECT-COVERAGE-4 1 11 lib/calc.ml 3 72 22 47 3 0 1 5" in
  match files with
  | [ f ] ->
      check "source" "lib/calc.ml" f.source;
      check "points by offset" "22:1 47:5 72:0"
        (String.concat " " (List.map (fun (o, c) -> Printf.sprintf "%d:%d" o c) f.points))
  | _ -> check "one file" "1" (string_of_int (List.length files))

let () =
  let files = Coverage.parse "BISECT-COVERAGE-4 2 6 a b.ml 1 3 1 0 4 c.ml 0 0" in
  check "a name with a space, and an empty file" "a b.ml=1 c.ml=0"
    (String.concat " " (List.map (fun (f : Coverage.file) -> Printf.sprintf "%s=%d" f.source (List.length f.points)) files))

(* which rows run *)
let () =
  let j = Yojson.Safe.from_string in
  let table =
    [
      j {|{"type":"node","id":"n1","name":"clamp","effect":"pure","effect_source":"user","compiled_module":"Sample__Calc"}|};
      j {|{"type":"node","id":"n2","name":"w","effect":"writes","compiled_module":"Sample__Calc"}|};
      j {|{"type":"node","id":"n3","name":"c","effect":"pure","effect_source":"changed","compiled_module":"Sample__Calc"}|};
      j {|{"type":"node","id":"n4","name":"nocmt","effect":"pure"}|};
      j {|{"type":"call","id":"c1","node":"n1","args":["0","10","5"],"state":"ok","repr":"exact","result":"5"}|};
      j {|{"type":"call","id":"c2","node":"n1","args":["0","10","⟦c1⟧"],"state":"ok","repr":"exact","result":"5"}|};
      j {|{"type":"call","id":"c3","node":"n1","args":["⟦c9⟧","1","2"],"state":"ok","repr":"exact","result":"1"}|};
      j {|{"type":"call","id":"c4","node":"n1","args":["1","2","3"],"state":"ok","repr":"unsupported","result":"<fun>"}|};
      j {|{"type":"call","id":"c5","node":"n2","args":[],"state":"ok","repr":"exact","result":"()"}|};
      j {|{"type":"call","id":"c6","node":"n3","args":[],"state":"ok","repr":"exact","result":"1"}|};
      j {|{"type":"call","id":"c7","node":"n4","args":[],"state":"ok","repr":"exact","result":"1"}|};
      j {|{"type":"call","id":"c8","node":"n1","args":["1","2","3"],"state":"eval_error","repr":"exact","result":"2"}|};
    ]
  in
  let show = function
    | Run r -> Printf.sprintf "%s run %s" r.id (call_expr r)
    | Skip (id, why) -> Printf.sprintf "%s skip %s" id why
  in
  check "plan"
    (String.concat "\n"
       [
         "c1 run Sample__Calc.clamp (0) (10) (5)";
         "c2 run Sample__Calc.clamp (0) (10) ((5))";
         "c3 skip refers to c9, which is not an exact row";
         "c4 skip its result is not exact";
         "c5 skip its function is not marked pure";
         "c6 skip its function changed since it was marked pure";
         "c7 skip its function has no compiled module (run crevice and come leveling)";
         "c8 skip it was not evaluated ok";
       ])
    (String.concat "\n" (List.map show (plan table)))

(* LLVM's export: code regions of the project's files only, by position; a static function's name plain; a
   broken count past OCaml's int as max_int *)
let () =
  let export =
    Yojson.Safe.from_string
      {|{"data":[{"functions":[
          {"name":"calc.c:helper","filenames":["/p/src/calc.c"],"regions":[[5,34,5,50,2,0,0,0]]},
          {"name":"pick","filenames":["/p/src/calc.c","/usr/include/x.h"],
           "regions":[[9,20,12,2,3,0,0,0],[10,7,10,12,3,0,0,4],[10,14,11,3,1,0,0,0],[11,5,11,9,9223372036854775807,0,0,0],[2,1,2,9,3,1,0,0],[8,1,8,5,0,0,0,2]]},
          {"name":"xt_profile_reset","filenames":["/embody/embody.c.hooks.c"],"regions":[[60,1,62,2,1,0,0,0]]}]}]}|}
  in
  let show (f : Llvm.file) =
    f.source ^ ": "
    ^ String.concat " " (List.map (fun (r : Llvm.region) -> Printf.sprintf "%s@%d:%d-%d:%d=%d" r.func r.line_start r.col_start r.line_end r.col_end r.count) f.regions)
  in
  check "llvm regions" "src/calc.c: helper@5:34-5:50=2 pick@9:20-12:2=3 pick@10:14-11:3=1 pick@11:5-11:9=4611686018427387903"
    (String.concat " | " (List.map show (Llvm.regions ~root:"/p" export)));
  check "offset" "3 6 8" (String.concat " " (List.map string_of_int [ Llvm.offset "ab\ncd\nef" 2 1; Llvm.offset "ab\ncd\nef" 3 1; Llvm.offset "ab\ncd\nef" 9 1 ]))

let () =
  if !failures > 0 then exit 1;
  print_endline "manuscript: all checks passed"
