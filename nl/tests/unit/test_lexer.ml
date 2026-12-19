let init () = ()
let toks s = match Nl.Lexer.tokenize ~file:"t" s with
  | l, [] -> List.map (fun t -> t.Nl.Lexer.tok) l
  | _, (_, _, m) :: _ -> failwith m
let () = Run.register "lexer: brackets and atoms" (fun () ->
  Run.eq (toks "(fn x [1 2] {a 1})")
    Nl.Lexer.[LParen; Atom (Ident,"fn"); Atom (Ident,"x"); LSquare; Atom (Int,"1"); Atom (Int,"2"); RSquare;
               LBrace; Atom (Ident,"a"); Atom (Int,"1"); RBrace; RParen; Eof])
let () = Run.register "lexer: colon forms" (fun () ->
  Run.eq (toks "(x : int) :usage x:expr ...")
    Nl.Lexer.[LParen; Atom (Ident,"x"); Atom (Ident,":"); Atom (Ident,"int"); RParen;
               Atom (Ident,":usage"); Atom (Ident,"x:expr"); Atom (Ident,"..."); Eof])
let () = Run.register "lexer: literals" (fun () ->
  Run.eq (toks "-7 0x1F 1_000 3.14 1e9 2. \"a\\n\" 'c' '\\n' true")
    Nl.Lexer.[Atom (Int,"-7"); Atom (Int,"0x1F"); Atom (Int,"1_000"); Atom (Float,"3.14"); Atom (Float,"1e9");
               Atom (Float,"2."); Atom (String,"\"a\\n\""); Atom (Char,"'c'"); Atom (Char,"'\\n'"); Atom (Bool,"true"); Eof])
let comment_msg =
  "nl has no comments: state it as a type, (requires ..)/(ensures ..), an (example ..) or (test ..); a reason goes in (lint-allow N \"..\") or (partial \"..\")"
let () = Run.register "lexer: each comment is parse/comment, lexing continues" (fun () ->
  match Nl.Lexer.tokenize ~file:"t" ";;; doc line\n(a) ; trailing\n(b ;x\n c)" with
  | l, ((code, sp, m) :: _ as es) ->
      Run.eq (List.length es) 3;
      List.iter (fun (c, _, m') -> Run.eq c "parse/comment"; Run.eq m' comment_msg) es;
      Run.eq code "parse/comment";
      Run.eq m comment_msg;
      Run.eq (String.length m) 152;
      Run.eq (List.map (fun (_, (sp : Nl.Loc.span), _) -> sp.start.off) es) [ 0; 17; 31 ];
      Run.eq sp.Nl.Loc.start.off 0;
      Run.eq (List.map (fun t -> t.Nl.Lexer.tok) l)
        Nl.Lexer.[LParen; Atom (Ident,"a"); RParen; LParen; Atom (Ident,"b"); Atom (Ident,"c"); RParen; Eof]
  | _, es -> failwith (Printf.sprintf "%d errors" (List.length es)))
let () = Run.register "lexer: ; inside strings and chars is not a comment; a;b is" (fun () ->
  Run.eq (toks "(s \"a;b\" ';')") Nl.Lexer.[LParen; Atom (Ident,"s"); Atom (String,"\"a;b\""); Atom (Char,"';'"); RParen; Eof];
  match Nl.Lexer.tokenize ~file:"t" "a;b" with
  | l, [ ("parse/comment", sp, _) ] ->
      Run.eq sp.Nl.Loc.start.off 1;
      Run.eq (List.map (fun t -> t.Nl.Lexer.tok) l) Nl.Lexer.[Atom (Ident,"a"); Eof]
  | _ -> failwith "shape")
let lex s = Nl.Lexer.tokenize ~file:"t" s
let only_comment s =
  match lex s with
  | l, [ ("parse/comment", sp, _) ] -> (List.map (fun t -> t.Nl.Lexer.tok) l, sp)
  | _, es -> failwith (Printf.sprintf "%d errors" (List.length es))
let () = Run.register "lexer: an escaped quote before ; keeps the string whole" (fun () ->
  Run.eq (toks "\"a\\\";b\"") Nl.Lexer.[Atom (String, "\"a\\\";b\""); Eof])
let () = Run.register "lexer: a CRLF comment line: the span and the skip stop at the CR" (fun () ->
  let l, sp = only_comment "(a) ; c\r\n(b)" in
  Run.eq sp.Nl.Loc.start.off 4;
  Run.eq sp.Nl.Loc.stop.off 7;
  Run.eq l Nl.Lexer.[LParen; Atom (Ident,"a"); RParen; LParen; Atom (Ident,"b"); RParen; Eof])
let () = Run.register "lexer: a file holding only a comment" (fun () ->
  let l, sp = only_comment ";; only\n" in
  Run.eq l Nl.Lexer.[Eof];
  Run.eq sp.Nl.Loc.start.off 0;
  let r = Nl.Reader.read_string ~file:"t" ";; only\n" in
  Run.eq (List.length r.tops) 0;
  Run.eq (List.map Nl.Diag.code r.diags) ["parse/comment"])
let () = Run.register "lexer: ; inside a (test ..) name is text" (fun () ->
  Run.eq (snd (lex "(test \"a; b\" true)")) [])
let () = Run.register "lexer: ; at EOF without a newline" (fun () ->
  let l, sp = only_comment "(a) ;" in
  Run.eq sp.Nl.Loc.start.off 4;
  Run.eq sp.Nl.Loc.stop.off 5;
  Run.eq l Nl.Lexer.[LParen; Atom (Ident,"a"); RParen; Eof])
let () = Run.register "lexer: bad escape is an error" (fun () ->
  Run.fails (fun () -> toks "\"\\q\""))
let () = Run.register "lexer: spans count col in scalars" (fun () ->
  match Nl.Lexer.tokenize ~file:"t" "\"é\" x" with
  | [_; x; _], [] -> Run.eq x.span.start.col 5; Run.eq x.span.start.off 5
  | _ -> failwith "shape")
let errs s = snd (Nl.Lexer.tokenize ~file:"t" s) <> []
let () = Run.register "lexer: malformed literals are errors" (fun () ->
  List.iter (fun s -> Run.eq ~show:string_of_bool (errs s) true) ["1_"; "\"abc"; "'a"; "0x"; "1.5.2"; "'\\q'"; "\"\\u{110000}\""; "#"])
let () = Run.register "lexer: ident forms" (fun () ->
  Run.eq (toks "-> ->> => <=> +. :: | - x' Module.name")
    Nl.Lexer.(List.map (fun s -> Atom (Nl.Sexp.Ident, s)) ["->"; "->>"; "=>"; "<=>"; "+."; "::"; "|"; "-"; "x'"; "Module.name"] @ [Eof]))
let () = Run.register "sexp: decoders" (fun () ->
  Run.eq (Nl.Sexp.int_value "0x1F") (Some 31);
  Run.eq (Nl.Sexp.int_value "-1_000") (Some (-1000));
  Run.eq (Nl.Sexp.int_value "1_") None;
  Run.eq (Nl.Sexp.string_value "\"a\\n\\x41\\u{e9}\"") (Some "a\nA\xc3\xa9");
  Run.eq (Nl.Sexp.string_value "\"\\q\"") None;
  Run.eq (Nl.Sexp.char_value "'\\''") (Some '\'');
  Run.eq (Nl.Sexp.char_value "'\\x41'") (Some 'A'))
let () = Run.register "lexer: non-ASCII char literal is bad" (fun () ->
  Run.eq ~show:string_of_bool (errs "'\xc3\xa9'") true)
let () = Run.register "lexer: bad literal skipped, lexing continues" (fun () ->
  match Nl.Lexer.tokenize ~file:"t" "a 1_ b \"\\q\" c" with
  | l, [e1; e2] ->
      Run.eq (List.map (fun t -> t.Nl.Lexer.tok) l)
        Nl.Lexer.[Atom (Ident,"a"); Atom (Ident,"b"); Atom (Ident,"c"); Eof];
      let off (_, (sp : Nl.Loc.span), _) = sp.start.off and code (c, _, _) = c in
      Run.eq (off e1) 2; Run.eq (off e2) 7;
      Run.eq (List.map code [e1; e2]) ["parse/bad-literal"; "parse/bad-literal"]
  | _ -> failwith "shape")
