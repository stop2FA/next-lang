A measure (06 §3) is a typed top-level form: its first parameter is a variant, record or list, any further
parameters are int, bool or a declared type, the body is a single match on the first parameter,
recursion only on the arm's own pattern variables (passing the extra parameters unchanged), and a
result sort of int, bool or a declared type. The Example 2 measure checks and is callable from
program code.

  $ nl check --format text sum-of.nl
  0 errors, 0 warnings

A violation is `refine/bad-measure`, and the file fails the check.

  $ nl check --format text two-params.nl
  two-params.nl:1:56 error refine/bad-measure: extra measure parameter `b` must be `int`, `bool` or a declared type
    fix: an extra parameter is a scalar the arms compare against: int, bool or a declared type
  1 errors, 0 warnings
  [1]
  $ nl check --format text not-structural.nl
  not-structural.nl:2:40 error refine/bad-measure: arm applies `len2` to `l`, which is not a pattern variable of this arm
    fix: restructure as a single structural match on the one parameter, recursing on its pattern variables
  not-structural.nl:2:34 error total/no-decrease: recursive call to `len2` does not decrease: argument 1 `l` is parameter `l` (not smaller than `l`)
    fix: add (decreases e) with an int measure that shrinks on every recursive call
    fix: mark it (partial "reason") if it is an event loop
  2 errors, 0 warnings
  [1]

A measure declared in a signature must be defined by the module body (06 §7.5).

  $ nl check --format text missing.nl
  missing.nl:1:1 error type/missing-item: the module lacks val size, which its signature requires
    fix: define val size in the module
  1 errors, 0 warnings
  [1]

Mutually recursive measures are checked as a group; each applies the other only to pattern variables.

  $ nl check --format text forest.nl
  0 errors, 0 warnings

A fn with a measure's name in another module is not a measure.

  $ nl check --format text shadow.nl
  0 errors, 0 warnings

Example 6 of 06 §13 (a module with an abstract measure, an invariant and refined sig vals; a
client through `open`) proves; refinement checking is on by default.

  $ nl check --format text ex6.nl
  0 errors, 0 warnings

A module body's `send` promising less than its signature's is `refine/violated` (06 §7.5).

  $ nl check --format text weak-sig.nl
  weak-sig.nl:11:10 error refine/violated: cannot show (= (Conn.quota result) (- (Conn.quota c) 1)) for signature of `Conn.send`; fails for (. c left)=1, (. result left)=1
    fix: add (assert (= (Conn.quota result) (- (Conn.quota c) 1))) before the failing expression
    fix: only if the needed fact is not expressible with existing measures
  1 errors, 0 warnings
  [1]

Obligations are proved, never dropped (09 §2): a division the checker cannot prove is the error
`refine/precondition`, not a warning. `--no-refine` skips the phase (no `refine/*`).

  $ nl check --format text divide.nl
  divide.nl:2:8 error refine/precondition: cannot show (<> b 0) for the divisor of /; fails for b=0
    fix: require (<> b 0)
    fix: return Error unless (<> b 0)
    fix: only if the needed fact is not expressible with existing measures
  1 errors, 0 warnings
  [1]
  $ nl check --no-refine --format text divide.nl
  0 errors, 0 warnings

`(decreases e)` is proved, not trusted (04 §2, 06 §6): non-negative and smaller at
every recursive call. `down-nat` proves; `down` fails both ways for an unbounded `n`.

  $ nl check --format text decreases.nl
  decreases.nl:3:17 error refine/decreases: cannot show (<= 0 (- n 1)) for the decreases measure at the call to `down`; fails for n=-4611686018427387904
    fix: guard the recursive call with a base case, or add a (requires …) under which the measure stays non-negative on this path
  decreases.nl:3:17 error refine/decreases: cannot show (< (- n 1) n) for the decreases measure at the call to `down`; fails for n=-4611686018427387904
    fix: require (< (- n 1) n)
    fix: only if the needed fact is not expressible with existing measures
    fix: refine `n` with a range, e.g. {x : int | (and (<= 0 x) (<= x N))}
  2 errors, 0 warnings
  [1]

The trust report (06 §8, 10 §2): the summary's `trust` object counts the `assume`s and the
`(partial)` functions; text mode lists the non-zero counts.

  $ nl check --format json --deterministic assume.nl
  {"summary":{"errors":0,"warnings":0,"suppressed":0,"trust":{"assumed":1,"nli_refined":0,"partial":1,"unsafe_sendable":0,"audited":0,"lint_allowed":0,"provenance":0},"contracts":{"fns":2,"contracted":0,"refined_types":0},"truncated":false,"ok":true}}
  $ nl check --format text assume.nl
  0 errors, 0 warnings (trust: 1 assumed, 1 partial)

`--deny-assume` turns every `assume` into the error `refine/assume-denied` (06 §5).

  $ nl check --deny-assume --format text assume.nl
  assume.nl:2:7 error refine/assume-denied: assume is denied by --deny-assume
    fix: replace the assume with an assert, or prove the fact
  1 errors, 0 warnings (trust: 1 assumed, 1 partial)
  [1]

Without z3 on PATH the file fails with one `refine/solver-missing` at its start (exit 2, an
environment error); `--no-refine` needs no z3.

  $ mkdir nobin && ln -s "$(command -v ocamlformat)" nobin/ocamlformat
  $ NL=$(command -v nl)
  $ PATH=$PWD/nobin $NL check --format text divide.nl
  divide.nl:1:1 error refine/solver-missing: z3 was not found on PATH; install Z3 4.13.3 or pass --no-refine
    fix: install Z3 4.13.3, or pass --no-refine
  1 errors, 0 warnings
  [2]
  $ PATH=$PWD/nobin $NL check --no-refine --format text divide.nl
  0 errors, 0 warnings

A z3 that is not the pinned 4.13.3 is one `refine/solver-version` warning per file; the check
still runs.

  $ mkdir oldz3 && printf '#!/bin/sh\n%s "$@" | sed -u "s/(:version \\"4.13.3\\")/(:version \\"4.8.0\\")/"\n' "$(command -v z3)" > oldz3/z3 && chmod +x oldz3/z3
  $ PATH=$PWD/oldz3:$PATH nl check --no-cache --format text divide.nl assume.nl
  assume.nl:1:1 warning refine/solver-version: z3 4.8.0 is not the pinned version 4.13.3; verdicts and the proof cache may not reproduce
    fix: install Z3 4.13.3
  divide.nl:1:1 warning refine/solver-version: z3 4.8.0 is not the pinned version 4.13.3; verdicts and the proof cache may not reproduce
    fix: install Z3 4.13.3
  divide.nl:2:8 error refine/precondition: cannot show (<> b 0) for the divisor of /; fails for b=0
    fix: require (<> b 0)
    fix: return Error unless (<> b 0)
    fix: only if the needed fact is not expressible with existing measures
  1 errors, 2 warnings (trust: 1 assumed, 1 partial)
  [1]

`--budget N` replaces the default rlimit of every obligation whose function has no `(budget n)`
(06 §9); a budget too small for the proof is `refine/timeout`, never a success.

  $ nl check --budget 1 --no-cache --format text assume.nl
  assume.nl:2:31 error refine/timeout: the solver exhausted its budget (rlimit 1) on precondition of argument 2 of /
    fix: add (assert (<> n 0)) before the failing expression
    fix: raise the budget: (budget 2)
  1 errors, 0 warnings (trust: 1 assumed, 1 partial)
  [1]

`nl type --node` gives the refinement the checker knows of a local variable (10 §3): a parameter's
written refinement, a let local's callee postcondition, and at a join the inferred refinement (06 §4).
A variable nothing is known of has no `refinement` field.

  $ nl type --deterministic --format json --node 0,5,2,1 type-refine.nl
  {"path":[0,5,2,1],"type":"int","refinement":"{i : int | (> i 0)}","env":[{"name":"k","type":"int"},{"name":"n","type":"int"},{"name":"o","type":"(option int)"},{"name":"l","type":"(list int)"},{"name":"i","type":"int"}]}
  {"summary":{"errors":0,"warnings":0,"suppressed":0,"trust":{"assumed":0,"nli_refined":1,"partial":0,"unsafe_sendable":0,"audited":0,"lint_allowed":0,"provenance":0},"contracts":{"fns":1,"contracted":1,"refined_types":0},"truncated":false,"ok":true}}
  $ nl type --deterministic --format json --node 0,5,2,2,1 type-refine.nl
  {"path":[0,5,2,2,1],"type":"int","refinement":"{n : int | (= n (len l))}","env":[{"name":"k","type":"int"},{"name":"n","type":"int"},{"name":"o","type":"(option int)"},{"name":"l","type":"(list int)"},{"name":"i","type":"int"}]}
  {"summary":{"errors":0,"warnings":0,"suppressed":0,"trust":{"assumed":0,"nli_refined":1,"partial":0,"unsafe_sendable":0,"audited":0,"lint_allowed":0,"provenance":0},"contracts":{"fns":1,"contracted":1,"refined_types":0},"truncated":false,"ok":true}}
  $ nl type --format text --node 0,5,2,2,2 type-refine.nl
  int
    refinement {k : int | (and (<> k 0) (> k 0) (>= k 0) (>= k 1))}
    k : int
    n : int
    o : (option int)
    l : (list int)
    i : int
  $ nl type --deterministic --format json --node 0,5,1,1,1,1 type-refine.nl
  {"path":[0,5,1,1,1,1],"type":"(option int)","env":[{"name":"n","type":"int"},{"name":"o","type":"(option int)"},{"name":"l","type":"(list int)"},{"name":"i","type":"int"}]}
  {"summary":{"errors":0,"warnings":0,"suppressed":0,"trust":{"assumed":0,"nli_refined":1,"partial":0,"unsafe_sendable":0,"audited":0,"lint_allowed":0,"provenance":0},"contracts":{"fns":1,"contracted":1,"refined_types":0},"truncated":false,"ok":true}}

The 06 §10 negative example (the fixture stats.nl: Example 2 with `(list int)` in place of
`(nelist int)`) gives the diagnostic of 06 §10 up to offsets: the message, code, spans, secondary,
expected/actual, env, obligation, counterexample and ranked fixes.

  $ nl check --deterministic stats.nl
  {"schema":1,"code":"refine/precondition","severity":"error","message":"cannot show (<> n 0) for the divisor of /; fails for (len xs)=0","explanation":"A call must establish what the callee requires (06 §6): each refined argument, the requires contract, a nonzero divisor for / and mod, the bounds of Array.get!; the checker sees only the callee's signature.","span":{"file":"stats.nl","start":186,"end":187,"line":6,"col":10,"end_line":6,"end_col":11,"path":[1,5,2,2]},"secondary":[{"span":{"file":"stats.nl","start":104,"end":114,"line":3,"col":17,"end_line":3,"end_col":27,"path":[1,2,0,2]},"label":"xs declared without a length refinement"}],"expected":"{d : int | (<> d 0)}","actual":"{n : int | (= n (len xs))}","env":[{"name":"xs","type":"(list int)","refinement":"true","source":"declared"},{"name":"s","type":"int","span":{"file":"stats.nl","start":134,"end":145,"line":4,"col":12,"end_line":4,"end_col":23},"refinement":"(if (in_range (sum-of xs)) (= s (sum-of xs)) true)","source":"inferred"},{"name":"n","type":"int","span":{"file":"stats.nl","start":158,"end":174,"line":5,"col":12,"end_line":5,"end_col":28},"refinement":"(= n (len xs))","source":"callee: List.length"}],"obligation":{"origin":"precondition of argument 2 of /","hypotheses":["(>= (len xs) 0)","(= n (len xs))"],"goal":"(<> n 0)","solver":"z3","verdict":"sat-negation","rlimit":5000000,"wrap_only":false},"counterexample":{"model":{"(len xs)":0,"n":0,"xs":"<list<int>#0>"},"may_be_spurious":false},"fixes":[{"kind":"strengthen_precondition","title":"require a non-empty list","applicability":"maybe","class":"local","edits":[{"file":"stats.nl","path":[1,2,0,2],"replace":"{l : (list int) | (> (len l) 0)}"}]},{"kind":"guard_and_return_result","title":"return Error on the empty list","applicability":"hint","class":"structural","edits":[{"file":"stats.nl","path":[1,5,2],"replace":"(if (= n 0) (Error Empty) (Ok (/ s n)))"}]},{"kind":"add_measure","title":"only if the needed fact is not expressible with existing measures","applicability":"hint","class":"local","edits":[]}],"related":{"doc":"nl-docs#refine/precondition","see":["refine/violated","refine/postcondition"]},"root_cause_id":"1636ae"}
  {"summary":{"errors":1,"warnings":0,"suppressed":0,"trust":{"assumed":0,"nli_refined":1,"partial":0,"unsafe_sendable":0,"audited":0,"lint_allowed":0,"provenance":0},"contracts":{"fns":1,"contracted":0,"refined_types":0},"truncated":false,"ok":false}}
  [1]
