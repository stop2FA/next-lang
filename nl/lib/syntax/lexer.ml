type token =
  | LParen | RParen | LSquare | RSquare | LBrace | RBrace
  | Atom of Sexp.atom_kind * string
  | Eof

type tok = { tok : token; span : Loc.span }

exception Lex_error of Loc.span * string

let comment_message =
  "nl has no comments: state it as a type, (requires ..)/(ensures ..), an (example ..) or (test ..); a reason goes in (lint-allow N \"..\") or (partial \"..\")"

let is_ws c = c = ' ' || c = '\t' || c = '\n' || c = '\r' || c = '\012'
let is_delim c = is_ws c || c = '(' || c = ')' || c = '[' || c = ']' || c = '{' || c = '}' || c = '"' || c = ';'
let is_alpha c = (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || c = '_'
let is_digit c = c >= '0' && c <= '9'
let is_opsym c = String.contains "+-*/<>=^@:.!?|~" c
let is_ident_start c = is_alpha c || is_opsym c
let is_ident_cont c = is_alpha c || is_digit c || c = '\'' || is_opsym c

(* Valid float lexeme: -? digits(_digits)* [. digits*] [e [+-] digits], with . or e present. *)
let float_ok s =
  let n = String.length s in
  let i = ref (if n > 0 && s.[0] = '-' then 1 else 0) in
  let digits ~allow_us =
    let st = !i in
    while !i < n && (is_digit s.[!i] || (allow_us && s.[!i] = '_')) do incr i done;
    !i > st && is_digit s.[st] && is_digit s.[!i - 1]
  in
  let seen = ref false in
  digits ~allow_us:true
  && (
    (if !i < n && s.[!i] = '.' then (
       seen := true;
       incr i;
       if !i < n && is_digit s.[!i] then digits ~allow_us:true else true)
     else true)
    && (
      if !i < n && (s.[!i] = 'e' || s.[!i] = 'E') then (
        seen := true;
        incr i;
        if !i < n && (s.[!i] = '+' || s.[!i] = '-') then incr i;
        digits ~allow_us:false)
      else true)
    && !i = n && !seen)

let tokenize ~file src =
  let n = String.length src in
  let i = ref 0 and line = ref 1 and col = ref 1 in
  let pos () = { Loc.off = !i; line = !line; col = !col } in
  let adv () =
    let c = src.[!i] in
    if c = '\n' then (incr line; col := 1)
    else if Char.code c land 0xC0 <> 0x80 then incr col;
    incr i
  in
  let span_from st = { Loc.file; start = st; stop = pos () } in
  let err st msg = raise (Lex_error (span_from st, msg)) in
  let out = ref [] in
  let emit tok st = out := { tok; span = span_from st } :: !out in
  let skip_to_eol () =
    while !i < n && src.[!i] <> '\n' && not (src.[!i] = '\r' && !i + 1 < n && src.[!i + 1] = '\n') do adv () done
  in
  let scan_escape st =
    (* at backslash *)
    adv ();
    if !i >= n then err st "unterminated escape";
    let c = src.[!i] in
    adv ();
    if c = 'x' then
      for _ = 1 to 2 do
        if !i < n && Sexp.is_hex src.[!i] then adv () else err st "bad \\x escape"
      done
  in
  let lex_string st =
    adv ();
    let closed = ref false in
    while not !closed do
      if !i >= n then err st "unterminated string"
      else
        match src.[!i] with
        | '"' -> adv (); closed := true
        | '\\' -> scan_escape st
        | _ -> adv ()
    done;
    let lex = String.sub src st.Loc.off (!i - st.Loc.off) in
    match Sexp.string_value lex with
    | Some _ -> emit (Atom (String, lex)) st
    | None -> err st "bad escape in string literal"
  in
  let lex_char st =
    adv ();
    if !i >= n then err st "unterminated char literal";
    (if src.[!i] = '\\' then scan_escape st
     else if src.[!i] = '\'' || src.[!i] = '\n' then err st "bad char literal"
     else (
       adv ();
       while !i < n && Char.code src.[!i] land 0xC0 = 0x80 do adv () done));
    if !i < n && src.[!i] = '\'' then adv () else err st "unterminated char literal";
    let lex = String.sub src st.Loc.off (!i - st.Loc.off) in
    match Sexp.char_value lex with
    | Some _ -> emit (Atom (Char, lex)) st
    | None -> err st "bad char literal (nl char is a single byte)"
  in
  (* a word starting with [~] or [?] that continues [[a-z_][A-Za-z0-9_']*:] ends at that colon:
     [~x:1] is the atom [~x:] then [1]; elsewhere [:] stays in the word *)
  let label_end st =
    let b = st.Loc.off in
    if (src.[b] = '~' || src.[b] = '?') && b + 1 < n && (match src.[b + 1] with 'a' .. 'z' | '_' -> true | _ -> false) then (
      let k = ref (b + 2) in
      while !k < n && (match src.[!k] with 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' | '\'' -> true | _ -> false) do incr k done;
      if !k < n && src.[!k] = ':' then Some (!k + 1) else None)
    else None
  in
  let lex_word st =
    (match label_end st with
     | Some e -> while !i < e do adv () done
     | None -> while !i < n && not (is_delim src.[!i]) do adv () done);
    let lex = String.sub src st.Loc.off (!i - st.Loc.off) in
    let c0 = lex.[0] in
    let numeric = is_digit c0 || (c0 = '-' && String.length lex > 1 && is_digit lex.[1]) in
    if numeric then (
      let is_hex_lit =
        let b = if c0 = '-' then String.sub lex 1 (String.length lex - 1) else lex in
        String.length b > 1 && b.[0] = '0' && (b.[1] = 'x' || b.[1] = 'X')
      in
      if Sexp.int_value lex <> None then emit (Atom (Int, lex)) st
      else if (not is_hex_lit) && float_ok lex then emit (Atom (Float, lex)) st
      else err st ("bad number literal: " ^ lex))
    else if lex = "true" || lex = "false" then emit (Atom (Bool, lex)) st
    else if is_ident_start c0 && String.for_all is_ident_cont lex then emit (Atom (Ident, lex)) st
    else err st ("unexpected character in token: " ^ lex)
  in
  let errors = ref [] in
  let scan_one c st =
    match c with
    | '(' -> adv (); emit LParen st
    | ')' -> adv (); emit RParen st
    | '[' -> adv (); emit LSquare st
    | ']' -> adv (); emit RSquare st
    | '{' -> adv (); emit LBrace st
    | '}' -> adv (); emit RBrace st
    | ';' ->
        skip_to_eol ();
        errors := ("parse/comment", span_from st, comment_message) :: !errors
    | '"' -> lex_string st
    | '\'' -> lex_char st
    | _ -> lex_word st
  in
  while !i < n do
    let c = src.[!i] in
    let st = pos () in
    if is_ws c then adv ()
    else (
      try scan_one c st
      with Lex_error (sp, m) ->
        (* skip the offending lexeme and keep lexing *)
        if !i = st.Loc.off then adv ();
        errors := ("parse/bad-literal", sp, m) :: !errors)
  done;
  emit Eof (pos ());
  (List.rev !out, List.rev !errors)
