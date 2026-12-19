(* The regex pass: every application of [Regex.of-text] / [Regex.of-text-with] in a typed
   file. The pattern must be a string literal at the call (regex/non-literal; the function passed as a value, or
   of-text-with applied to fewer than two arguments, is one too); the literal is pre-scanned for what the nl rules
   refuse or [Re.Perl] reads wrongly, then parsed by the parser the runtime uses (regex/bad-pattern). Errors only,
   phase [regex]; it reads [Tast] and never rewrites it, and never compiles or runs an automaton. *)

open Tast

let of_text_ml = "Nl_rt_regex.of_text"
let of_text_with_ml = "Nl_rt_regex.of_text_with"
let unwrap = Sql_check.unwrap

(* the pattern's 1-based argument position when [e] references one of the two constructors *)
let target (e : expr) =
  match Sql_check.prelude_ml e with
  | Some ml when ml = of_text_ml -> Some 1
  | Some ml when ml = of_text_with_ml -> Some 2
  | _ -> None

exception Found

let mentions (f : file) =
  try
    List.iter (Infer.iter_expr (fun e -> if target e <> None then raise Found)) (Sql_check.roots f);
    false
  with Found -> true

let non_literal_message =
  "the pattern of Regex.of-text must be a string literal at the call: it is compiled when the file is checked"

let non_literal_hint = "build a pattern from data with Regex.lit, seq, alt, anything and group"
let m_empty = "an empty pattern matches everywhere: use Regex.lit \"\" if that is meant"
let m_backref = "a back-reference is not supported: re has no back-references; write a byte as \\xHH"
let m_look = "lookahead and lookbehind are not supported"
let m_flags = "inline flags are not supported: pass (list flag) to Regex.of-text-with"
let m_comment = "a pattern carries no comment: nl has none"

let m_bracket_byte =
  "a non-ASCII character inside [..] matches byte by byte: write it outside the brackets or as an alternation"

let m_quant = "a quantifier after a non-ASCII character repeats only its last byte: write (?:\xc3\xa9)+"
let m_not_word = "`[\\W]` means `[\\w]` in re: write `[^\\w]`"

(* re 1.14 reads the digits of \x{..} in reverse (perl.ml in_brace conses them), so \x{41} is the byte 0x14 *)
let m_hex_brace = "re reads \\x{HH} with its two digits swapped: write a byte as \\xHH"
let m_parse = "the pattern does not parse under Perl syntax"
let m_unsupported = "the pattern uses a construct re does not support"

(* ---------- the pre-scan: the grammar of Re.Perl (perl.ml), walked without building anything ---------- *)

exception Refuse of string

(* the pre-scan cannot follow the text from here on (a construct the parser refuses): it stops and the parser decides *)
exception Stop

let posix_names = [ "alpha"; "alnum"; "ascii"; "blank"; "cntrl"; "digit"; "lower"; "print"; "space"; "upper"; "word"; "punct"; "graph"; "xdigit" ]

let prescan s =
  let n = String.length s in
  let at i = if i < n then Some s.[i] else None in
  let high c = Char.code c >= 0x80 in
  let octal i = match at i with Some '0' .. '7' -> true | _ -> false in
  let starts i p = i + String.length p <= n && String.sub s i (String.length p) = p in
  (* a POSIX class after "[:" at [i], as Posix_class.parse reads it: the index after ":]" *)
  let posix i =
    let i = if at i = Some '^' then i + 1 else i in
    match List.find_opt (starts i) posix_names with
    | Some name when starts (i + String.length name) ":]" -> i + String.length name + 2
    | _ -> raise Stop
  in
  (* a bracket expression whose '[' ends before [i]: the index after its closing ']'; a ']' first is a member *)
  let bracket i =
    let i = if at i = Some '^' then i + 1 else i in
    let rec loop i first =
      match at i with
      | None -> raise Stop
      | Some ']' when not first -> i + 1
      | Some '[' -> (
          match at (i + 1) with
          | Some '=' -> raise Stop
          | Some ':' -> loop (posix (i + 2)) false
          | Some '.' -> (
              match at (i + 2) with
              | Some c when high c -> raise (Refuse m_bracket_byte)
              | Some _ when at (i + 3) = Some '.' && at (i + 4) = Some ']' -> loop (i + 5) false
              | _ -> raise Stop)
          | _ -> loop (i + 1) false)
      | Some '\\' -> (
          match at (i + 1) with
          | None -> raise Stop
          | Some 'W' -> raise (Refuse m_not_word)
          | Some '1' .. '9' -> raise (Refuse m_backref)
          | Some '0' when octal (i + 2) -> raise (Refuse m_backref)
          | Some c when high c -> raise (Refuse m_bracket_byte)
          | Some _ -> loop (i + 2) false)
      | Some c when high c -> raise (Refuse m_bracket_byte)
      | Some _ -> loop (i + 1) false
    in
    loop i true
  in
  (* the body of \Q..\E from [i]: the index after its \E *)
  let rec quote i =
    match at i with
    | None -> raise Stop
    | Some '\\' -> ( match at (i + 1) with None -> raise Stop | Some 'E' -> i + 2 | Some _ -> quote (i + 2))
    | Some _ -> quote (i + 1)
  in
  (* [prev_high]: the atom just read is a single non-ASCII byte *)
  let rec main i prev_high =
    match at i with
    | None -> ()
    | Some '\\' -> (
        match at (i + 1) with
        | None -> raise Stop
        | Some '1' .. '9' -> raise (Refuse m_backref)
        | Some '0' when octal (i + 2) -> raise (Refuse m_backref)
        | Some 'o' when at (i + 2) = Some '{' -> raise (Refuse m_backref)
        | Some 'x' when at (i + 2) = Some '{' -> raise (Refuse m_hex_brace)
        | Some 'Q' -> main (quote (i + 2)) false
        | Some c -> main (i + 2) (high c))
    | Some '[' -> main (bracket (i + 1)) false
    | Some '(' ->
        (if at (i + 1) = Some '?' then
           match at (i + 2) with
           | Some ('=' | '!') -> raise (Refuse m_look)
           | Some '<' when at (i + 3) = Some '=' || at (i + 3) = Some '!' -> raise (Refuse m_look)
           | Some '#' -> raise (Refuse m_comment)
           | Some ('i' | 'm' | 's' | 'x' | 'U') -> raise (Refuse m_flags)
           | _ -> ());
        main (if at (i + 1) = Some '?' then i + 2 else i + 1) false
    | Some ('*' | '+' | '?' | '{') when prev_high -> raise (Refuse m_quant)
    | Some c -> main (i + 1) (high c)
  in
  if n = 0 then Some m_empty
  else match main 0 false with () -> None | exception Refuse m -> Some m | exception Stop -> None

let pattern_error s =
  match prescan s with
  | Some m -> Some m
  | None -> (
      match Re.Perl.re_result ~opts:[] s with
      | Ok _ -> None
      | Error `Parse_error -> Some m_parse
      | Error `Not_supported -> Some m_unsupported
      | exception (Invalid_argument _ | Failure _) -> Some m_parse)

(* ---------- the pass ---------- *)

let hint = { Diag.title = non_literal_hint; applicability = Hint; kind = None; cls = Local; edits = [] }
let non_literal (e : expr) = Diag.make ~code:"regex/non-literal" ~span:e.loc ~path:e.path ~fixes:[ hint ] non_literal_message

let check_file (f : file) : Diag.t list =
  let acc = ref [] and heads = ref [] in
  let visit (e : expr) =
    match e.e with
    | App (h, args) when target (unwrap h) <> None -> (
        let h = unwrap h in
        heads := h :: !heads;
        let k = Option.get (target h) in
        match List.nth_opt args (k - 1) with
        | None -> acc := non_literal h :: !acc
        | Some arg -> (
            let pat = unwrap arg in
            match pat.e with
            | Lit (Ast.LString s) -> (
                match pattern_error s with
                | Some m -> acc := Diag.make ~code:"regex/bad-pattern" ~span:pat.loc ~path:pat.path m :: !acc
                | None -> ())
            | _ -> acc := non_literal arg :: !acc))
    | Var _ when target e <> None && not (List.memq e !heads) -> acc := non_literal e :: !acc
    | _ -> ()
  in
  List.iter (Infer.iter_expr visit) (Sql_check.roots f);
  Diag.sort !acc
