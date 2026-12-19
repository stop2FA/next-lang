nl check --apply machine-applicable (10 §3): apply every machine-applicable fix by node path on
the pre-expansion tree, write the file in canonical form, recheck, and print
{"applied":[root_cause_id...]} before the recheck's diagnostics and summary. The inputs are
read-only in the sandbox, so each case works on a copy.

A non-exhaustive match: the fix inserts todo arms; the recheck shows only total/todo warnings.

  $ cat color.nl > a.nl
  $ nl check --format json --deterministic a.nl | grep -o '"code":"[a-z/-]*"\|"root_cause_id":"[0-9a-f]*"'
  "code":"total/nonexhaustive"
  "root_cause_id":"874c8e"
  $ nl check --apply machine-applicable --format json --deterministic a.nl
  {"applied":["874c8e"]}
  {"schema":1,"code":"total/todo","severity":"warning","message":"todo: Green","explanation":"A (todo ...) type-checks at any type but aborts at runtime; it is a stub that must be replaced before the program is finished.","span":{"file":"a.nl","start":105,"end":119,"line":7,"col":12,"end_line":7,"end_col":26,"path":[1,5,3,1]},"fixes":[{"title":"replace the (todo ...) with an implementation","applicability":"hint","class":"local","edits":[]}],"related":{"doc":"nl-docs#total/todo","see":[]},"root_cause_id":"31ec4c"}
  {"schema":1,"code":"total/todo","severity":"warning","message":"todo: Blue","explanation":"A (todo ...) type-checks at any type but aborts at runtime; it is a stub that must be replaced before the program is finished.","span":{"file":"a.nl","start":131,"end":144,"line":8,"col":11,"end_line":8,"end_col":24,"path":[1,5,4,1]},"fixes":[{"title":"replace the (todo ...) with an implementation","applicability":"hint","class":"local","edits":[]}],"related":{"doc":"nl-docs#total/todo","see":[]},"root_cause_id":"ab492b"}
  {"summary":{"errors":0,"warnings":2,"suppressed":0,"trust":{"assumed":0,"nli_refined":0,"partial":0,"unsafe_sendable":0,"audited":0,"lint_allowed":0,"provenance":0},"contracts":{"fns":1,"contracted":0,"refined_types":0},"truncated":false,"ok":true}}
  $ cat a.nl
  (type color
    (| Red Green Blue))
  
  (fn name ((c : color)) : string
    (match c
      (Red "red")
      (Green (todo "Green"))
      (Blue (todo "Blue"))))

Applying again finds nothing machine-applicable; text mode prints the same data.

  $ nl check --apply machine-applicable --format text a.nl
  applied:
  a.nl:7:12 warning total/todo: todo: Green
    fix: replace the (todo ...) with an implementation
  a.nl:8:11 warning total/todo: todo: Blue
    fix: replace the (todo ...) with an implementation
  0 errors, 2 warnings

A parse error: the reader's own machine fix (insert the missing `)`) is applied, then rechecked.

  $ cat unclosed.nl > b.nl
  $ nl check --apply machine-applicable --format text b.nl
  applied: b468d4
  0 errors, 0 warnings
  $ cat b.nl
  (fn f ((x : int)) : int
    (+ x 1))
  
  (fn g () : int
    (f 2))

A clean file is not rewritten and nothing is applied.

  $ cat clean.nl > c.nl
  $ nl check --apply machine-applicable --format json --deterministic c.nl
  {"applied":[]}
  {"summary":{"errors":0,"warnings":0,"suppressed":0,"trust":{"assumed":0,"nli_refined":0,"partial":0,"unsafe_sendable":0,"audited":0,"lint_allowed":0,"provenance":0},"contracts":{"fns":1,"contracted":0,"refined_types":0},"truncated":false,"ok":true}}
  $ cmp clean.nl c.nl

A fix computed inside a macro expansion (here the match is inside a cond, which expands to if)
has expanded-tree paths, so it is skipped with the call site to edit instead; the file is left
alone and the recheck still reports the error.

  $ cat in-macro.nl > d.nl
  $ nl check --apply machine-applicable --format text d.nl
  applied:
  skipped 14d5c1: path is in macro output; edit the call site at [1,5]
  d.nl:4:23 error total/nonexhaustive: match on color misses 2 cases
    fix: add arms for Green and Blue
    fix: add wildcard
  1 errors, 0 warnings
  [1]
  $ cmp in-macro.nl d.nl
  $ nl check --apply machine-applicable --format json --deterministic d.nl | head -1
  {"applied":[],"skipped":[{"id":"14d5c1","reason":"path is in macro output","call_path":[1,5]}]}

Only machine-applicable is accepted.

  $ nl check --apply maybe a.nl
  nl: --apply maybe: only machine-applicable is supported
  [2]
