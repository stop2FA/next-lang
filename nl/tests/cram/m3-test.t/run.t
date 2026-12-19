`nl test` builds the emitted project and runs its tests (10 §3, 05 §1-2).

  $ nl test --format json --seed 42 --deterministic pass.nl
  {"test":"double of two","status":"pass"}
  {"test":"double of zero","status":"pass"}
  {"test":"double of a small int is non-negative","status":"pass"}
  {"summary":{"tests":3,"passed":3,"failed":0,"timeouts":0,"seed":42,"ok":true}}
  $ nl test --format json --seed 42 --deterministic fail.nl
  {"test":"wrong sum","status":"fail"}
  {"test":"right sum","status":"pass"}
  {"summary":{"tests":2,"passed":1,"failed":1,"timeouts":0,"seed":42,"ok":false}}
  [1]

A failing property reports the minimal counterexample and the seed; a rerun is identical.

  $ nl test --format json --seed 42 --deterministic prop.nl
  {"test":"small","status":"fail","counterexample":"100","seed":42}
  {"summary":{"tests":1,"passed":0,"failed":1,"timeouts":0,"seed":42,"ok":false}}
  [1]
  $ nl test --format json --seed 42 --deterministic prop.nl
  {"test":"small","status":"fail","counterexample":"100","seed":42}
  {"summary":{"tests":1,"passed":0,"failed":1,"timeouts":0,"seed":42,"ok":false}}
  [1]

A test that hangs is a timeout; the tests after it still run.

  $ nl test --format json --seed 42 --deterministic --timeout 1 hang.nl
  {"test":"hangs","status":"timeout"}
  {"test":"after the hang","status":"pass"}
  {"summary":{"tests":2,"passed":1,"failed":0,"timeouts":1,"seed":42,"ok":false}}
  [1]

A test-io body runs under Eio; what it writes to stdout precedes the runner's lines.

  $ nl test --format json --seed 42 --deterministic io.nl
  hello from test
  {"test":"writes","status":"pass"}
  {"summary":{"tests":1,"passed":1,"failed":0,"timeouts":0,"seed":42,"ok":true}}
  $ nl test --format json --seed 42 --deterministic --filter nothing pass.nl
  {"summary":{"tests":0,"passed":0,"failed":0,"timeouts":0,"seed":42,"ok":true}}

A file with an error is not built; no tests run.

  $ nl test --format json --seed 42 --deterministic bad.nl
  {"schema":1,"code":"type/mismatch","severity":"error","message":"expected bool, found int","explanation":"A branch must have the type the context requires; the found type is not it.","span":{"file":"bad.nl","start":12,"end":22,"line":1,"col":13,"end_line":1,"end_col":23,"path":[0,2]},"expected":"bool","actual":"int","fixes":[{"title":"annotate or change the expression to bool","applicability":"hint","class":"local","edits":[]}],"related":{"doc":"nl-docs#type/mismatch","see":["type/ambiguous"]},"root_cause_id":"9630dd"}
  {"schema":1,"code":"type/mismatch","severity":"error","message":"expected int, found bool","explanation":"A branch must have the type the context requires; the found type is not it.","span":{"file":"bad.nl","start":17,"end":21,"line":1,"col":18,"end_line":1,"end_col":22,"path":[0,2,2]},"expected":"int","actual":"bool","fixes":[{"title":"annotate or change the expression to int","applicability":"hint","class":"local","edits":[]}],"related":{"doc":"nl-docs#type/mismatch","see":["type/ambiguous"]},"root_cause_id":"aeb9d7"}
  {"summary":{"errors":2,"warnings":0,"suppressed":0,"trust":{"assumed":0,"nli_refined":0,"partial":0,"unsafe_sendable":0,"audited":0,"lint_allowed":0,"provenance":0},"contracts":{"fns":0,"contracted":0,"refined_types":0},"truncated":false,"ok":false}}
  [1]

Text mode, two files.

  $ nl test --format text --seed 42 pass.nl fail.nl
  PASS double of two
  PASS double of zero
  PASS double of a small int is non-negative
  FAIL wrong sum
  PASS right sum
  5 tests, 1 failed, 0 timed out (seed 42)
  [1]

Opening prelude modules (Sexp, Gen, Yojson.Safe) emits no OCaml open; unqualified constructors
take their shim spelling (11 §1.1, §6).

  $ nl test --format json --seed 42 --deterministic open-prelude.nl
  {"test":"opened gen","status":"pass"}
  {"test":"opened","status":"pass"}
  {"summary":{"tests":2,"passed":2,"failed":0,"timeouts":0,"seed":42,"ok":true}}

A derived generator for a type recursive under `list` shares its size among the elements, so a
property over a rose tree finishes well inside the timeout (08 §11 item 9).

  $ nl test --format json --seed 42 --deterministic --cases 20 --timeout 10 rose.nl
  {"test":"rose is small","status":"pass"}
  {"summary":{"tests":1,"passed":1,"failed":0,"timeouts":0,"seed":42,"ok":true}}

An abort inside a test (todo, a runtime check, Gen.such-that exhaustion) fails the test with its
message; in a property the counterexample is kept (05 §1). Property bodies are refinement-checked
like test bodies (06 §4.4), so the contract property is a compile-time refine/precondition; the
runtime abort is shown with --no-refine.

  $ nl test --no-refine --format json --seed 42 --deterministic aborts.nl | grep -v '"severity":"warning"'
  {"test":"todo","status":"fail","diagnostic":"nl: todo at aborts.nl:3 later"}
  {"test":"contract","status":"fail","counterexample":"-1","diagnostic":"nl: runtime check failed: aborts.nl:1:37: requires (> x 0)","seed":42}
  {"test":"such-that exhausted","status":"fail","diagnostic":"nl: runtime check failed: Gen.such-that: predicate rejected 100 values in a row","seed":42}
  {"test":"such-that shrinks","status":"fail","counterexample":"2000","seed":42}
  {"summary":{"tests":4,"passed":0,"failed":4,"timeouts":0,"seed":42,"ok":false}}

`--keep DIR` reuses an earlier nl test project: its modules are replaced, so a file from the
previous run no longer runs (10 §3). A non-empty DIR that is not one is refused.

  $ nl test --format text --seed 42 --keep kp fail.nl
  FAIL wrong sum
  PASS right sum
  2 tests, 1 failed, 0 timed out (seed 42)
  [1]
  $ nl test --format text --seed 42 --keep kp pass.nl
  PASS double of two
  PASS double of zero
  PASS double of a small int is non-negative
  3 tests, 0 failed, 0 timed out (seed 42)
  $ ls kp/src
  dune
  pass.ml
  $ mkdir other && touch other/notes.txt
  $ nl test --format text --seed 42 --keep other pass.nl
  nl: --keep other: directory is not empty and is not an earlier nl test project (missing marker: dune-project (name nl_test_lib) and test/run.ml runner)
  [2]

A user's own dune project with the same layout is refused too, and keeps its sources.

  $ mkdir -p mine/src mine/test && echo '(lang dune 3.0)(name mine)' > mine/dune-project
  $ echo 'let () = Nl_rt.Test.main ()' > mine/test/run.ml && echo 'let x = 1' > mine/src/mine.ml
  $ nl test --format text --seed 42 --keep mine pass.nl
  nl: --keep mine: directory is not empty and is not an earlier nl test project (missing marker: dune-project (name nl_test_lib))
  [2]
  $ ls mine/src
  mine.ml

A failing property over `(tree point)`, both derived `show`: the counterexample is rendered by
`show-tree` with `pp-point` for the element (05 §2).

  $ nl test --format json --seed 42 --deterministic tree-cx.nl | grep -v '"severity":"warning"'
  {"test":"only leaves","status":"fail","counterexample":"\"(Node (Leaf, { x = 0; y = 0 }, Leaf))\"","seed":42}
  {"summary":{"tests":1,"passed":0,"failed":1,"timeouts":0,"seed":42,"ok":false}}
