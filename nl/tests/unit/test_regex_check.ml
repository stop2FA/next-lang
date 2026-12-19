(* the regex pass (Regex_check): the literal rule, the pre-scan messages, the
   parser's two refusals, the roots it walks, and the user-.nli audit clause for a val that builds a Regex.t. *)

module R = Nl.Regex_check

let show = String.concat ","
let errs src = List.filter Nl.Diag.is_error (Testlib.diags src)
let codes src = List.map Nl.Diag.code (errs src)

(* an nl string literal holding [p] *)
let lit p =
  let b = Buffer.create 16 in
  String.iter (function '\\' -> Buffer.add_string b "\\\\" | '"' -> Buffer.add_string b "\\\"" | c -> Buffer.add_char b c) p;
  "\"" ^ Buffer.contents b ^ "\""

let val_of p = Printf.sprintf "(val r : Regex.t (Regex.of-text %s))\n" (lit p)

(* the one diagnostic of [src], with its code and message *)
let one src =
  match errs src with
  | [ d ] -> (d.code, d.message)
  | ds -> failwith ("expected one diagnostic, got " ^ show (List.map (fun (d : Nl.Diag.t) -> d.code ^ ": " ^ d.message) ds))

let bad p msg =
  Run.eq ~show:(fun (c, m) -> c ^ ": " ^ m) (one (val_of p)) ("regex/bad-pattern", msg);
  Run.eq (String.length msg < 160) true

(* the column of the diagnostic's primary span *)
let col src = match errs src with [ d ] -> d.primary.span.start.col | _ -> -1

let m_empty = "an empty pattern matches everywhere: use Regex.lit \"\" if that is meant"
let m_backref = "a back-reference is not supported: re has no back-references; write a byte as \\xHH"
let m_look = "lookahead and lookbehind are not supported"
let m_flags = "inline flags are not supported: pass (list flag) to Regex.of-text-with"
let m_comment = "a pattern carries no comment: nl has none"
let m_bracket_byte = "a non-ASCII character inside [..] matches byte by byte: write it outside the brackets or as an alternation"
let m_quant = "a quantifier after a non-ASCII character repeats only its last byte: write (?:\xc3\xa9)+"
let m_not_word = "`[\\W]` means `[\\w]` in re: write `[^\\w]`"
let m_parse = "the pattern does not parse under Perl syntax"
let m_unsupported = "the pattern uses a construct re does not support"
let m_hex_brace = "re reads \\x{HH} with its two digits swapped: write a byte as \\xHH"
let m_non_literal = "the pattern of Regex.of-text must be a string literal at the call: it is compiled when the file is checked"

let init () =
  Run.register "regex-check: a literal pattern is accepted" (fun () ->
    Run.eq ~show (codes (val_of "\\d+")) [];
    Run.eq ~show (codes (val_of "^(?:a|b)[^\\w\\s]*(?<n>x)\\Q.*\\E$")) [];
    Run.eq ~show (codes "(val r : Regex.t (Regex.of-text-with [Regex.Caseless Regex.Multiline] \"^a\"))\n") []);
  Run.register "regex-check: the non-literal message and hint" (fun () ->
    Run.eq (String.length m_non_literal) 106;
    Run.eq ~show:Fun.id R.non_literal_message m_non_literal;
    Run.eq ~show:Fun.id R.non_literal_hint "build a pattern from data with Regex.lit, seq, alt, anything and group";
    let src = "(fn f ((s : string)) : Regex.t (Regex.of-text s))\n" in
    match errs src with
    | [ d ] ->
        Run.eq ~show:Fun.id d.message m_non_literal;
        Run.eq ~show (List.map (fun (x : Nl.Diag.fix) -> x.title) d.fixes) [ R.non_literal_hint ]
    | _ -> failwith "expected one diagnostic");
  Run.register "regex-check: a let-bound literal is regex/non-literal at the argument" (fun () ->
    let src = "(val r : Regex.t (let ((p \"a+\")) (Regex.of-text p)))\n" in
    Run.eq ~show (codes src) [ "regex/non-literal" ];
    Run.eq (col src) 49);
  Run.register "regex-check: a parameter and a concatenation are regex/non-literal" (fun () ->
    Run.eq ~show (codes "(fn f ((s : string)) : Regex.t (Regex.of-text s))\n") [ "regex/non-literal" ];
    Run.eq ~show (codes "(fn f ((s : string)) : Regex.t (Regex.of-text-with [] s))\n") [ "regex/non-literal" ];
    Run.eq ~show (codes "(val r : Regex.t (Regex.of-text (^ \"a\" \"b\")))\n") [ "regex/non-literal" ]);
  Run.register "regex-check: of-text as a value and a partial of-text-with are regex/non-literal at the head" (fun () ->
    let src = "(val f : (-> string Regex.t) Regex.of-text)\n" in
    Run.eq ~show (codes src) [ "regex/non-literal" ];
    Run.eq (col src) 30;
    let src = "(val f : (-> string Regex.t) (Regex.of-text-with [Regex.Caseless]))\n" in
    Run.eq ~show (codes src) [ "regex/non-literal" ];
    Run.eq (col src) 31);
  Run.register "regex-check: the flag list need not be a literal" (fun () ->
    Run.eq ~show (codes "(val r : Regex.t (let ((fl [Regex.Caseless])) (Regex.of-text-with fl \"abc\")))\n") [];
    Run.eq ~show (codes "(fn f ((fl : (list Regex.flag))) : Regex.t (Regex.of-text-with fl \"abc\"))\n") []);
  Run.register "regex-check: empty pattern" (fun () -> bad "" m_empty);
  Run.register "regex-check: back-reference" (fun () ->
    bad "(a)\\1" m_backref;
    bad "[\\7]" m_backref);
  Run.register "regex-check: lookahead and lookbehind" (fun () ->
    bad "a(?=b)" m_look;
    bad "a(?!b)" m_look;
    bad "(?<=a)b" m_look;
    bad "(?<!a)b" m_look);
  Run.register "regex-check: inline flags" (fun () ->
    bad "(?i)abc" m_flags;
    bad "(?m)^a" m_flags;
    bad "(?s)." m_flags;
    bad "(?x)a" m_flags;
    bad "(?U)a*" m_flags);
  Run.register "regex-check: pattern comment" (fun () -> bad "a(?#note)b" m_comment);
  Run.register "regex-check: non-ASCII inside a bracket" (fun () ->
    bad "[\xc3\xa9]" m_bracket_byte;
    bad "[^a\xc3\xa9]" m_bracket_byte);
  Run.register "regex-check: quantifier after a non-ASCII byte" (fun () ->
    bad "caf\xc3\xa9+" m_quant;
    bad "\xc3\xa9*" m_quant;
    bad "\xc3\xa9?" m_quant;
    bad "\xc3\xa9{2}" m_quant);
  Run.register "regex-check: \\W inside a bracket" (fun () -> bad "[\\W]" m_not_word);
  Run.register "regex-check: Parse_error" (fun () ->
    bad "(" m_parse;
    bad "a{2,1}" m_parse);
  Run.register "regex-check: Not_supported" (fun () ->
    bad "[[=a=]]" m_unsupported;
    bad "[\\0]" m_unsupported);
  Run.register "regex-check: what the pre-scan passes (grammar as perl.ml walks it)" (fun () ->
    let none p = Run.eq ~show:(Option.value ~default:"None") (R.pattern_error p) None in
    none "\xc3\xa9";
    none "(?:\xc3\xa9)+";
    none "\\Q\xc3\xa9+(?i)\\E";
    none "[]a]";
    none "[^]a]";
    none "[[:alpha:]\\w]";
    none "[^\\w]";
    none "\\W+";
    none "\\\\1";
    none "[(?i)]";
    none "(?<name>a)";
    none "\\x41{2}";
    Run.eq ~show:(Option.value ~default:"None") (R.pattern_error "\\101") (Some m_backref);
    Run.eq ~show:(Option.value ~default:"None") (R.prescan "a(?i)[\xc3\xa9]") (Some m_flags);
    Run.eq ~show:(Option.value ~default:"None") (R.prescan "[\xc3\xa9](?i)") (Some m_bracket_byte));
  Run.register "regex-check: every message is under 160 bytes" (fun () ->
    List.iter
      (fun m -> Run.eq ~show:(fun n -> Printf.sprintf "%d: %s" n m) (min (String.length m) 160) (String.length m))
      [ m_empty; m_backref; m_hex_brace; m_look; m_flags; m_comment; m_bracket_byte; m_quant; m_not_word; m_parse; m_unsupported; m_non_literal; R.non_literal_hint ]);
  Run.register "regex-check: one diagnostic per literal, two literals two diagnostics" (fun () ->
    Run.eq ~show (codes (val_of "(?i)(?=a)")) [ "regex/bad-pattern" ];
    Run.eq ~show (codes (val_of "(" ^ "(val s : Regex.t (Regex.of-text \"\"))\n")) [ "regex/bad-pattern"; "regex/bad-pattern" ]);
  Run.register "regex-check: the roots: a test, a contract, a module body, a top-level val" (fun () ->
    Run.eq ~show (codes "(test \"t\" (Regex.matches? (Regex.of-text \"(\") \"a\"))\n") [ "regex/bad-pattern" ];
    Run.eq ~show (codes "(fn f ((s : string)) : int (requires (Regex.matches? (Regex.of-text \"(\") s)) 0)\n") [ "regex/bad-pattern" ];
    Run.eq ~show (codes "(module M (val r : Regex.t (Regex.of-text \"(\")))\n") [ "regex/bad-pattern" ];
    Run.eq ~show (codes (val_of "(")) [ "regex/bad-pattern" ]);
  Run.register "regex-check: a file without of-text runs no check" (fun () ->
    let typed src = match Testlib.run ~file:"test.nl" src with Some f, _ -> f | None, ds -> failwith (show (List.map Nl.Diag.code ds)) in
    let f = typed "(val r : Regex.t (Regex.seq [(Regex.lit \"a\") Regex.anything]))\n" in
    Run.eq (R.mentions f) false;
    Run.eq ~show (List.map Nl.Diag.code (R.check_file f)) [];
    Run.eq (R.mentions (typed (val_of "a+"))) true);
  Run.register "regex-check: a user .nli val building Regex.t from a string needs (audit ..)" (fun () ->
    let with_nli nli =
      let d = Testlib.temp_dir "nl-rxc" "" in
      Out_channel.with_open_bin (Filename.concat d "x.nli") (fun oc -> output_string oc nli);
      List.filter Nl.Diag.is_error (snd (Testlib.run ~send:false ~file:(Filename.concat d "t.nl") "(import X (ocaml \"x.nli\"))\n"))
    in
    let cs nli = List.map Nl.Diag.code (with_nli nli) in
    (match with_nli "(val mk : (-> string Regex.t))\n" with
     | [ d ] ->
         Run.eq ~show:Fun.id d.code "nli/provenance-audit";
         Run.eq ~show:Fun.id d.message
           "`mk` builds a `Regex.t` from `string`, a text the compiler never read (regex/non-literal); add `(audit \"...\")`"
     | ds -> failwith (show (List.map Nl.Diag.code ds)));
    Run.eq ~show (cs "(val mk : (-> Req.text Regex.t))\n") [ "nli/provenance-audit" ];
    Run.eq ~show (cs "(val mk : (-> string Regex.t) (audit \"reviewed: callers pass constants\"))\n") [];
    Run.eq ~show (cs "(val mk : (-> int Regex.t))\n") [];
    Run.eq ~show (cs "(val r : Regex.t)\n") [])

(* the literal-rule bypasses (parameter defaults, user .nli shims and clause (f)
   shapes) and every octal escape *)
let nli_diags ?(send = true) files =
  let d = Testlib.temp_dir "nl-rxc" "" in
  List.iter (fun (n, c) -> Out_channel.with_open_bin (Filename.concat d n) (fun oc -> output_string oc c)) files;
  let prog = List.assoc "t.nl" files in
  List.filter Nl.Diag.is_error (snd (Testlib.run ~send ~file:(Filename.concat d "t.nl") prog))

let one_nli ?send nli =
  match nli_diags ?send [ ("x.nli", nli); ("t.nl", "(import X (ocaml \"x.nli\"))\n") ] with
  | [ d ] -> (d.code, d.message)
  | ds -> failwith ("expected one diagnostic, got " ^ show (List.map (fun (d : Nl.Diag.t) -> d.code ^ ": " ^ d.message) ds))

let shown (c, m) = c ^ ": " ^ m

let init_bypasses () =
  Run.register "regex-check: a parameter default naming Regex.of-text is regex/non-literal at the reference" (fun () ->
    let src = "(fn f ((s : string) (?mk : (-> string Regex.t) = Regex.of-text) (u : unit)) : Regex.t (mk s))\n" in
    Run.eq ~show:shown (one src) ("regex/non-literal", m_non_literal);
    let at = Str.search_forward (Str.regexp_string "Regex.of-text)") src 0 in
    Run.eq (col src) (at + 1));
  Run.register "regex-check: mentions sees a parameter default" (fun () ->
    let src = "(module M (fn f ((s : string) (?mk : (-> string Regex.t) = Regex.of-text) (u : unit)) : Regex.t (mk s)))\n" in
    Run.eq ~show (codes src) [ "regex/non-literal" ]);
  Run.register "regex-check: every octal escape is refused" (fun () ->
    bad "\\012" m_backref;
    bad "a\\01" m_backref;
    bad "\\o{101}" m_backref;
    bad "[\\012]" m_backref;
    bad "\\101" m_backref;
    bad "\\0" m_unsupported;
    Run.eq ~show (codes (val_of "\\\\012")) [];
    Run.eq ~show (codes (val_of "\\x0a")) []);
  Run.register "regex-check: clause (f) shapes need (audit ..)" (fun () ->
    let refused nli = Run.eq ~show:Fun.id (fst (one_nli ~send:false nli)) "nli/provenance-audit" in
    let clean nli = Run.eq ~show (List.map Nl.Diag.code (nli_diags ~send:false [ ("x.nli", nli); ("t.nl", "(import X (ocaml \"x.nli\"))\n") ])) [] in
    refused "(val mk : (-> string (option Regex.t)))\n";
    refused "(val mk : (-> string (-> int Regex.t)))\n";
    refused "(val mk : (-> (list string) Regex.t))\n";
    refused "(val mk : (-> a Regex.t))\n";
    refused "(type u Regex.t)\n(val mk : (-> string u))\n";
    Run.eq ~show:Fun.id (snd (one_nli ~send:false "(type h opaque (shim \"string\"))\n(val h-of : (-> string h) (shim \"String.trim\"))\n(val mk : (-> h Regex.t))\n"))
      "`mk` builds a `Regex.t` from `h`, a text the compiler never read (regex/non-literal); add `(audit \"...\")`";
    refused "(type h opaque)\n(type w (record (x : h)))\n(val mk : (-> w Regex.t))\n";
    clean "(type h opaque (shim \"string\"))\n(val mk : (-> h Regex.t) (audit \"reviewed: h holds constants\"))\n";
    clean "(type h opaque (shim \"string\"))\n(val mk : (-> h int))\n");
  Run.register "regex-check: a cross-file alias of Regex.t is not Regex.t" (fun () ->
    let ds =
      nli_diags ~send:false
        [ ("a.nli", "(type t Regex.t)\n");
          ("b.nli", "(val mk : (-> string A.t))\n");
          ("t.nl", "(import A (ocaml \"a.nli\"))\n(import B (ocaml \"b.nli\"))\n(fn f ((s : string)) : bool (Regex.matches? (B.mk s) \"x\"))\n") ]
    in
    Run.eq ~show (List.map Nl.Diag.code ds) [ "type/mismatch" ]);
  Run.register "regex-check: a user .nli may not shim Nl_rt_regex or Re" (fun () ->
    let regex_msg what = what ^ " is not importable; a pattern is compiled from a literal when the file is checked: use Regex (regex/non-literal)" in
    let forbidden nli what =
      let c, m = one_nli nli in
      Run.eq ~show:Fun.id c "send/forbidden-import";
      Run.eq ~show:Fun.id m (regex_msg what);
      Run.eq (String.length m < 160) true
    in
    forbidden "(val mk : (-> string Regex.t) (shim \"Nl_rt_regex.of_text\") (audit \"x\"))\n" "Nl_rt_regex.of_text";
    forbidden "(type r opaque (shim \"Nl_rt_regex.t\"))\n" "Nl_rt_regex.t";
    forbidden "(type re opaque (shim \"Re.re\"))\n" "Re.re";
    forbidden "(val compile : (-> string int) (shim \"Re.Perl.compile_pat\"))\n" "Re.Perl.compile_pat";
    let c, m = one_nli "(val up : (-> string string) (shim \"Nl_rt.String.uppercase_ascii\"))\n" in
    Run.eq ~show:Fun.id c "send/forbidden-import";
    Run.eq ~show:Fun.id m
      "Nl_rt.String.uppercase_ascii is not importable; the runtime is reached only through the prelude modules that wrap it (11 §6)";
    let _, m = one_nli "(val sp : (-> int int) (shim \"Nl_rt.Par.spawn\"))\n" in
    Run.eq ~show:Fun.id m "Nl_rt.Par.spawn is not importable; use Par (07 §6)");
  (* re 1.14 reads \x{HH} with its digits reversed *)
  Run.register "regex-check: \\x{ is refused, \\xHH is accepted" (fun () ->
    bad "\\x{41}" m_hex_brace;
    bad "a\\x{4}" m_hex_brace;
    Run.eq ~show (codes (val_of "\\x41")) [];
    Run.eq ~show (codes (val_of "\\Q\\x{41}\\E")) [];
    (* only the empty literal is refused *)
    List.iter (fun p -> Run.eq ~show (codes (val_of p)) []) [ "\\Q\\E"; "()"; "a{0}" ];
    Run.eq (String.length m_hex_brace) 65);
  (* every OCaml regex library that parses pattern text at run time is a forbidden head *)
  Run.register "regex-check: a user .nli may not shim Str, Pcre or a legacy Re_* module" (fun () ->
    Run.eq ~show Nl.Nli.regex_shim_heads
      [ "Nl_rt_regex"; "Re"; "Str"; "Pcre"; "Pcre2"; "Re2"; "Re_perl"; "Re_pcre"; "Re_posix"; "Re_str"; "Re_emacs"; "Re_glob" ];
    let forbidden nli what =
      Run.eq ~show:shown (one_nli nli)
        ("send/forbidden-import", what ^ " is not importable; a pattern is compiled from a literal when the file is checked: use Regex (regex/non-literal)")
    in
    forbidden "(val rx : (-> string int) (shim \"Str.regexp\"))\n" "Str.regexp";
    forbidden "(val rx : (-> string int) (shim \"Pcre.regexp\"))\n" "Pcre.regexp";
    forbidden "(type rx opaque (shim \"Str.regexp\"))\n" "Str.regexp";
    forbidden "(val rx : (-> string int) (shim \"Re__Perl.compile_pat\"))\n" "Re.Perl.compile_pat";
    forbidden "(val rx : (-> string int) (shim \"Re_perl.compile_pat\"))\n" "Re_perl.compile_pat";
    (* a dotless val shim is emitted as <import>.<shim>, and checked so *)
    let dotless =
      match nli_diags [ ("x.nli", "(val rx : (-> string int) (shim \"regexp\"))\n"); ("t.nl", "(import Str (ocaml \"x.nli\"))\n") ] with
      | [ d ] -> (d.code, d.message)
      | ds -> failwith (show (List.map (fun (d : Nl.Diag.t) -> d.code) ds))
    in
    Run.eq ~show:shown dotless
      ("send/forbidden-import", "Str.regexp is not importable; a pattern is compiled from a literal when the file is checked: use Regex (regex/non-literal)");
    (* a relative shim is emitted as written after `open Re`, so it is read as Re.<shim> too *)
    let relative =
      match
        nli_diags
          [ ("x.nli", "(val rx : (-> string int) (shim \"Perl.compile_pat\"))\n"); ("t.nl", "(import Re (ocaml \"x.nli\"))\n(open Re)\n") ]
      with
      | [ d ] -> (d.code, d.message)
      | ds -> failwith (show (List.map (fun (d : Nl.Diag.t) -> d.code) ds))
    in
    Run.eq ~show:shown relative
      ("send/forbidden-import", "Re.Perl.compile_pat is not importable; a pattern is compiled from a literal when the file is checked: use Regex (regex/non-literal)"));
  (* the fix title of each send/forbidden-import family *)
  Run.register "regex-check: the hints of the regex and runtime shim refusals" (fun () ->
    let title nli =
      match nli_diags [ ("x.nli", nli); ("t.nl", "(import X (ocaml \"x.nli\"))\n") ] with
      | [ d ] -> String.concat "|" (List.map (fun (x : Nl.Diag.fix) -> x.title) d.fixes)
      | ds -> failwith (show (List.map Nl.Diag.code ds))
    in
    let regex_hint = "use Regex.of-text on a literal, or Regex.lit, seq, alt, anything and group" in
    Run.eq ~show:Fun.id (title "(type re opaque (shim \"Re.re\"))\n") regex_hint;
    Run.eq ~show:Fun.id (title "(val mk : (-> string Regex.t) (shim \"Nl_rt_regex.of_text\") (audit \"x\"))\n") regex_hint;
    Run.eq ~show:Fun.id (title "(val rx : (-> string int) (shim \"Str.regexp\"))\n") regex_hint;
    Run.eq ~show:Fun.id (title "(val up : (-> string string) (shim \"Nl_rt.String.uppercase_ascii\"))\n") "use the prelude module that wraps it");
  (* a literal pattern is checked under every root, not only inside fn bodies *)
  Run.register "regex-check: the roots: a top-level val initialiser, an example, a property, a functor body" (fun () ->
    Run.eq ~show (codes "(val b : bool (Regex.matches? (Regex.of-text \"(\") \"a\"))\n") [ "regex/bad-pattern" ];
    Run.eq ~show (codes "(example (Regex.matches? (Regex.of-text \"(\") \"a\"))\n") [ "regex/bad-pattern" ];
    Run.eq ~show (codes "(property \"p\" ((n Gen.small-int)) (Regex.matches? (Regex.of-text \"(\") (Int.to_string n)))\n") [ "regex/bad-pattern" ];
    Run.eq ~show
      (codes "(functor F ((X : (sig (type t)))) (val r : Regex.t (Regex.of-text \"(\")))\n")
      [ "regex/bad-pattern" ])
