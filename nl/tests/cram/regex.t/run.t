Regex: a native-only prelude module over re, whose runtime is the sub-library
nl_rt.regex. A program reaching a Regex shim links nl_rt.regex in its emitted dune:

  $ nl check --format text words.nl
  0 errors, 0 warnings

  $ nl emit --format text --out p words.nl
  $ cat p/src/dune
  (library
   (name words)
   (libraries nl_rt nl_rt.regex))

Every Regex item carries (target ocaml), so under --target melange each use is refused:

  $ nl check --format text --target melange words.nl
  words.nl:1:27 error emit/target-unsupported: `Regex.t` exists under the ocaml target only
  words.nl:1:28 error emit/target-unsupported: `Regex.of-text` exists under the ocaml target only
  words.nl:2:53 error emit/target-unsupported: `Regex.match` exists under the ocaml target only
  words.nl:2:82 error emit/target-unsupported: `Regex.matched` exists under the ocaml target only
  words.nl:2:101 error emit/target-unsupported: `Regex.find-all` exists under the ocaml target only
  5 errors, 0 warnings
  [1]

Module mode cannot inline nl_rt.regex: it is emit/runtime-needed unless --allow-runtime, which reports the library:

  $ mkdir into && nl emit --format text --module words.nl --into into
  words.nl:1:1 error emit/runtime-needed: `words.nl` needs the library `nl_rt.regex`, which module mode cannot inline; pass `--allow-runtime` and add `nl_rt.regex` to the target's libraries
    fix: pass --allow-runtime and add the library to the target
  1 errors, 0 warnings
  [1]

  $ mkdir into2 && nl emit --format text --module words.nl --into into2 --allow-runtime
  nl: words links: nl_rt.regex
  into2/words.ml

A user file named re.nl would shadow re's own module Re: its module name is reserved (Regex itself is not):

  $ nl check --format text re.nl
  re.nl:1:1 error emit/module-name-reserved: module name `Re` collides with an OCaml library module; rename the file
    fix: rename the file
  1 errors, 0 warnings
  [1]

  $ nl check --format text nl_rt_regex.nl
  nl_rt_regex.nl:1:1 error emit/module-name-reserved: module name `Nl_rt_regex` collides with an OCaml library module; rename the file
    fix: rename the file
  1 errors, 0 warnings
  [1]

A nested user module Re is renamed in the emitted OCaml, so it never shadows re:

  $ nl emit --format text --out q nested.nl
  $ grep -o 'module Re_\|Re_\.one' q/src/nested.ml
  module Re_
  Re_.one

  $ nl check --format text regex.nl
  0 errors, 0 warnings

A pattern literal is compiled when the file is checked: re's own parser, after a pre-scan for what nl refuses (here an
inline flag), reports regex/bad-pattern at the literal:

  $ nl check --format json --deterministic bad-pattern.nl
  {"schema":1,"code":"regex/bad-pattern","severity":"error","message":"inline flags are not supported: pass (list flag) to Regex.of-text-with","explanation":"A pattern literal is Perl syntax as re reads it: no back-references, octal escapes or \\x{..} escapes (write a byte as \\xHH), no lookaround, inline flags or (?# comments, never empty, and no non-ASCII byte inside [..] or before a quantifier, since matching is over bytes; [\\W] is refused because re reads it as [\\w].","span":{"file":"bad-pattern.nl","start":37,"end":46,"line":1,"col":38,"end_line":1,"end_col":47,"path":[0,4,1]},"fixes":[],"related":{"doc":"nl-docs#regex/bad-pattern","see":[]},"root_cause_id":"0a86d7"}
  {"summary":{"errors":1,"warnings":0,"suppressed":0,"trust":{"assumed":0,"nli_refined":0,"partial":0,"unsafe_sendable":0,"audited":0,"lint_allowed":0,"provenance":0},"contracts":{"fns":0,"contracted":0,"refined_types":0},"truncated":false,"ok":false}}
  [1]

A pattern that is not a literal at the call is regex/non-literal:

  $ nl check --format text non-literal.nl
  non-literal.nl:1:53 error regex/non-literal: the pattern of Regex.of-text must be a string literal at the call: it is compiled when the file is checked
    fix: build a pattern from data with Regex.lit, seq, alt, anything and group
  1 errors, 0 warnings
  [1]
