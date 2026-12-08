(* Just enough of dune's S-expressions to add a field to a stanza: atoms and
   quoted strings are kept as written (raw), comments are dropped. *)

type t = Atom of string | List of t list

exception Parse_error of string

let parse (s : string) : t list =
  let n = String.length s in
  let pos = ref 0 in
  let peek () = if !pos < n then Some s.[!pos] else None in
  let rec skip () =
    match peek () with
    | Some (' ' | '\t' | '\n' | '\r') -> incr pos; skip ()
    | Some ';' ->
        while !pos < n && s.[!pos] <> '\n' do incr pos done;
        skip ()
    | Some '#' when !pos + 1 < n && s.[!pos + 1] = '|' ->
        pos := !pos + 2;
        while !pos + 1 < n && not (s.[!pos] = '|' && s.[!pos + 1] = '#') do incr pos done;
        pos := !pos + 2;
        skip ()
    | Some '#' when !pos + 1 < n && s.[!pos + 1] = ';' ->
        pos := !pos + 2;
        ignore (value ());
        skip ()
    | _ -> ()
  and value () =
    skip ();
    match peek () with
    | None -> raise (Parse_error "unexpected end")
    | Some '(' ->
        incr pos;
        let items = ref [] in
        let rec loop () =
          skip ();
          match peek () with
          | Some ')' -> incr pos
          | None -> raise (Parse_error "unclosed (")
          | _ -> items := value () :: !items; loop ()
        in
        loop ();
        List (List.rev !items)
    | Some ')' -> raise (Parse_error "unexpected )")
    | Some '"' ->
        let start = !pos in
        incr pos;
        while !pos < n && s.[!pos] <> '"' do
          if s.[!pos] = '\\' then incr pos;
          incr pos
        done;
        incr pos;
        Atom (String.sub s start (!pos - start))
    | Some _ ->
        let start = !pos in
        while
          !pos < n
          && not (List.mem s.[!pos] [ ' '; '\t'; '\n'; '\r'; '('; ')'; '"'; ';' ])
        do incr pos done;
        Atom (String.sub s start (!pos - start))
  in
  let acc = ref [] in
  let rec top () =
    skip ();
    if !pos < n then (acc := value () :: !acc; top ())
  in
  top ();
  List.rev !acc

let rec to_string = function
  | Atom a -> a
  | List l -> "(" ^ String.concat " " (List.map to_string l) ^ ")"

let field name = function
  | List items ->
      List.find_map
        (function List (Atom a :: rest) when a = name -> Some rest | _ -> None)
        items
  | Atom _ -> None
