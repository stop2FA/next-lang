The termination check (04 §2) runs inside `nl check`: a recursive call that passes no strict
sub-term of a parameter is the error `total/no-decrease` (an argument swap is the classic case).

  $ nl check --format json --deterministic swap.nl
  {"schema":1,"code":"total/no-decrease","severity":"error","message":"recursive call to `f` does not decrease: argument 1 `b` is parameter `b` (not smaller than `a`); argument 2 `a` is parameter `a` (not smaller than `b`)","explanation":"Every recursive call must pass a strict sub-term of some parameter (04 §2); add (decreases e) or mark the function (partial \"reason\").","span":{"file":"swap.nl","start":48,"end":55,"line":1,"col":49,"end_line":1,"end_col":56,"path":[0,5,3]},"secondary":[{"span":{"file":"swap.nl","start":51,"end":52,"line":1,"col":52,"end_line":1,"end_col":53,"path":[0,5,3,1]},"label":"argument 1 `b` is parameter `b` (not smaller than `a`)"},{"span":{"file":"swap.nl","start":53,"end":54,"line":1,"col":54,"end_line":1,"end_col":55,"path":[0,5,3,2]},"label":"argument 2 `a` is parameter `a` (not smaller than `b`)"}],"fixes":[{"title":"add (decreases e) with an int measure that shrinks on every recursive call","applicability":"hint","class":"local","edits":[]},{"title":"mark it (partial \"reason\") if it is an event loop","applicability":"hint","class":"local","edits":[]}],"related":{"doc":"nl-docs#total/no-decrease","see":[]},"root_cause_id":"abe6ae"}
  {"summary":{"errors":1,"warnings":0,"suppressed":0,"trust":{"assumed":0,"nli_refined":0,"partial":0,"unsafe_sendable":0,"audited":0,"lint_allowed":0,"provenance":0},"contracts":{"fns":1,"contracted":0,"refined_types":0},"truncated":false,"ok":false}}
  [1]
  $ nl check --format text swap.nl
  swap.nl:1:49 error total/no-decrease: recursive call to `f` does not decrease: argument 1 `b` is parameter `b` (not smaller than `a`); argument 2 `a` is parameter `a` (not smaller than `b`)
    fix: add (decreases e) with an int measure that shrinks on every recursive call
    fix: mark it (partial "reason") if it is an event loop
  1 errors, 0 warnings
  [1]

A `letrec` function has no attributes, so it must be structural; the fix is to lift it.

  $ nl check --format text letrec-reject.nl
  letrec-reject.nl:2:28 error total/no-decrease: recursive call to `go` does not decrease: argument 1 `…` is not a sub-term of a parameter
    fix: lift it to a top-level fn to use (decreases e) or (partial "reason")
  1 errors, 0 warnings
  [1]

`(partial "reason")` accepts an event loop with no diagnostics.

  $ nl check --format text partial-accept.nl
  0 errors, 0 warnings (trust: 1 partial)

`(decreases e)` exempts the function from the structural check. The measure itself is the
refinement checker's (06 §6): the fixture requires `n` to be non-negative, so it is non-negative on
entry and drops at the call.

  $ nl check --format json --deterministic decreases-accept.nl
  {"summary":{"errors":0,"warnings":0,"suppressed":0,"trust":{"assumed":0,"nli_refined":0,"partial":0,"unsafe_sendable":0,"audited":0,"lint_allowed":0,"provenance":0},"contracts":{"fns":1,"contracted":1,"refined_types":0},"truncated":false,"ok":true}}

A partial function does not taint its mate: `step` calls `loop`, which is a leaf of the proof.

  $ nl check --format text mate.nl
  0 errors, 0 warnings (trust: 1 partial)

A `(partial)` function cannot appear in a `requires`, `ensures` or `decreases` predicate: logic
must be total (04 §2). Only direct references are found.

  $ nl check --format text partial-logic.nl
  partial-logic.nl:2:39 error total/partial-in-logic: partial function `tick` used in requires
  1 errors, 0 warnings (trust: 1 partial)
  [1]
