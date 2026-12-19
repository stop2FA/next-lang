open Lexer

type result = { tops : Sexp.top list; diags : Diag.t list }

exception Abort of int (* token index at which reading restarts *)

let closer_of = function Sexp.Paren -> RParen | Square -> RSquare | Brace -> RBrace
let closer_str = function Sexp.Paren -> ")" | Square -> "]" | Brace -> "}"
let opener_str = function Sexp.Paren -> "(" | Square -> "[" | Brace -> "{"

let tok_str = function
  | LParen -> "(" | RParen -> ")" | LSquare -> "[" | RSquare -> "]" | LBrace -> "{" | RBrace -> "}"
  | _ -> "?"

let read_string ~file src =
  let tl, lex_errs = Lexer.tokenize ~file src in
  let toks = Array.of_list tl in
  let pos = ref 0 in
  let diags = ref [] in
  let lex_errs = ref lex_errs in
  let tops = ref [] and ntops = ref 0 in
  (* path of the innermost open list; None at top level *)
  let ctx : int list option ref = ref None in
  let broken = ref false in
  let report d = diags := d :: !diags in
  let cur_path () = match !ctx with Some p -> p | None -> [ !ntops ] in
  (* lexical errors located before [off] belong to the current context *)
  let flush_lex off =
    let rec go () =
      match !lex_errs with
      | (code, sp, m) :: rest when sp.Loc.start.off < off ->
          lex_errs := rest;
          report (Diag.make ~code ~span:sp ~path:(cur_path ()) m);
          go ()
      | _ -> ()
    in
    go ()
  in
  let is_resync t = t.tok = LParen && t.span.start.col = 1 in
  let next_sig () = toks.(!pos) in
  (* first index >= from holding a column-1 opener (or Eof) *)
  let resync from =
    let j = ref from in
    while toks.(!j).tok <> Eof && not (is_resync toks.(!j)) do incr j done;
    !j
  in
  let br_of = function LParen -> Some Sexp.Paren | LSquare -> Some Square | LBrace -> Some Brace | _ -> None in
  let rec parse_node path t : Sexp.t =
    match t.tok with
    | Atom (k, s) -> incr pos; { Sexp.node = Atom (k, s); span = t.span; path; mark = None; origin = None }
    | _ -> parse_list path t (Option.get (br_of t.tok))
  and parse_list path opener br =
    incr pos;
    let outer = !ctx in
    ctx := Some path;
    let kids = ref [] and k = ref 0 in
    let last_span = ref opener.span in
    let unclosed () =
      broken := true;
      let fix =
        match !kids with
        | last :: _ ->
            Diag.{ title = "insert the missing `" ^ closer_str br ^ "`"; applicability = Machine; kind = None; cls = Local;
                   edits = [ Insert_after { file; path = last.Sexp.path; insert_after = closer_str br } ] }
        | [] ->
            Diag.{ title = "close the empty `" ^ opener_str br ^ "`"; applicability = Machine; kind = None; cls = Local;
                   edits = [ Replace { file; path; replace = opener_str br ^ closer_str br } ] }
      in
      report
        (Diag.make ~code:"parse/unbalanced-paren" ~span:opener.span ~path
           ~fixes:[ fix ] ~expected:(closer_str br)
           ("unclosed `" ^ opener_str br ^ "`: missing `" ^ closer_str br ^ "`"));
      !last_span
    in
    let rec loop () =
      let t = next_sig () in
      flush_lex t.span.start.off;
      match t.tok with
      | Eof -> unclosed ()
      | LParen when t.span.start.col = 1 -> unclosed ()
      | RParen | RSquare | RBrace ->
          if t.tok = closer_of br then (incr pos; t.span)
          else (
            report
              (Diag.make ~code:"parse/unbalanced-paren" ~span:t.span ~path
                 ~secondary:[ (opener.span, path, "`" ^ opener_str br ^ "` opened here") ]
                 ~fixes:
                   [ Diag.{ title = "close with `" ^ closer_str br ^ "`"; applicability = Hint; kind = None; cls = Local; edits = [] } ]
                 ~expected:(closer_str br) ~actual:(tok_str t.tok)
                 ("mismatched bracket: expected `" ^ closer_str br ^ "` but found `" ^ tok_str t.tok ^ "`"));
            raise (Abort (resync (!pos + 1))))
      | _ ->
          let c = parse_node (path @ [ !k ]) t in
          incr k;
          kids := c :: !kids;
          last_span := c.span;
          loop ()
    in
    let close_span = loop () in
    ctx := outer;
    { Sexp.node = List (br, List.rev !kids); span = Loc.merge opener.span close_span; path; mark = None; origin = None }
  in
  let finished = ref false in
  while not !finished do
    let t = toks.(!pos) in
    flush_lex t.span.start.off;
    match t.tok with
    | Eof -> finished := true
    | RParen | RSquare | RBrace ->
        report
          (Diag.make ~code:"parse/unbalanced-paren" ~span:t.span ~path:[ !ntops ]
             ~fixes:
               [ Diag.{ title = "delete the extra `" ^ tok_str t.tok ^ "`"; applicability = Hint; kind = None; cls = Local; edits = [] } ]
             ~actual:(tok_str t.tok) ("unexpected closing `" ^ tok_str t.tok ^ "` with no open bracket"));
        incr pos
    | Atom (_, s) ->
        report
          (Diag.make ~code:"parse/unexpected-atom" ~span:t.span ~path:[ !ntops ]
             ~fixes:
               [ Diag.{ title = "wrap in a list"; applicability = Maybe; kind = None; cls = Local;
                        edits = [ Replace { file; path = [ !ntops ]; replace = "(" ^ s ^ ")" } ] } ]
             ~actual:s ("expected a form at top level, found atom `" ^ s ^ "`"));
        incr pos
    | LParen | LSquare | LBrace -> (
        broken := false;
        match parse_node [ !ntops ] t with
        | form ->
            tops := { Sexp.form; broken = !broken } :: !tops;
            incr ntops
        | exception Abort r ->
            ctx := None;
            pos := r)
  done;
  flush_lex max_int;
  { tops = List.rev !tops; diags = List.rev !diags }

let read_file path = read_string ~file:path (Source.read path)
