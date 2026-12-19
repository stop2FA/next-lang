The send pass: a parallel branch that captures a local value is rejected. racy.nl is
07 §13 E4 verbatim; the diagnostic is exactly the 07 E4 object, key order included.

  $ nl check --format json --deterministic racy.nl
  {"schema":1,"code":"send/unsendable-capture","severity":"error","message":"parallel branches a and b capture total : (ref int), which is local","explanation":"A parallel branch runs on another domain, so everything it captures must be sendable; (ref a) is always local.","span":{"file":"racy.nl","start":94,"end":99,"line":4,"col":16,"end_line":4,"end_col":21,"path":[0,5,2,2,1,1]},"secondary":[{"span":{"file":"racy.nl","start":44,"end":49,"line":2,"col":10,"end_line":2,"end_col":15,"path":[0,5,1,0,0]},"label":"total bound here with grade local (G-Local)"}],"expected":"branch closure of mode sendable","actual":"branch closure of mode local","env":[{"name":"total","type":"(ref int)"},{"name":"pool","type":"Par.pool"}],"unsafe_sites":[{"span":{"file":"racy.nl","start":94,"end":99,"line":4,"col":16,"end_line":4,"end_col":21,"path":[0,5,2,2,1,1]},"type":"(ref int)","reason":"captured by branch a"},{"span":{"file":"racy.nl","start":137,"end":142,"line":5,"col":16,"end_line":5,"end_col":21,"path":[0,5,2,3,1,1]},"type":"(ref int)","reason":"captured by branch b"}],"fixes":[{"title":"return values from the branches and combine them in the body","applicability":"maybe","class":"local","edits":[{"file":"racy.nl","path":[0,5,2],"replace":"(parallel pool (a 1) (b 1) (+ a b))"}]},{"title":"use an atomic: (Atomic.make 0), (Atomic.incr total), (Atomic.get total)","applicability":"hint","class":"structural","edits":[]}],"related":{"doc":"nl-docs#send/unsendable-capture","see":["send/not-sendable-type"]},"root_cause_id":"a27fd6"}
  {"summary":{"errors":1,"warnings":0,"suppressed":0,"trust":{"assumed":0,"nli_refined":0,"partial":0,"unsafe_sendable":0,"audited":0,"lint_allowed":0,"provenance":0},"contracts":{"fns":1,"contracted":0,"refined_types":0},"truncated":false,"ok":false}}
  [1]
  $ nl check --format text racy.nl
  racy.nl:4:16 error send/unsendable-capture: parallel branches a and b capture total : (ref int), which is local
    fix: return values from the branches and combine them in the body
    fix: use an atomic: (Atomic.make 0), (Atomic.incr total), (Atomic.get total)
  1 errors, 0 warnings
  [1]

E5: the result of a lock body leaves the critical section, so it must be sendable.

  $ nl check --format text leak.nl
  leak.nl:2:36 error send/lock-escape: the body of Mutex.with_lock returns (Hashtbl.t string int), which is local (G-Local), so the guarded contents would escape the lock
    fix: return a sendable projection: (Hashtbl.length tbl)
    fix: return a copy: (Hashtbl.to-list tbl)
  1 errors, 0 warnings
  [1]

The E5 variant: storing the guarded table in domain-local storage fails at Par.Dls.set's
(sendable a) instantiation; the written parameter type (domain_local (Hashtbl.t string int)) is
itself ill-formed (07 G-DLocal), one diagnostic per rule.

  $ nl check --format text dls.nl
  dls.nl:1:54 error send/not-sendable-type: `(domain_local (Hashtbl.t string int))` is not well-formed: (Hashtbl.t string int) must be sendable, but it is local (G-Local)
    fix: use a sendable type here, or a type variable
  dls.nl:2:51 error send/not-sendable-type: `Par.Dls.set` requires `a` sendable, but it is instantiated with (Hashtbl.t string int), which is local (G-Local)
  2 errors, 0 warnings
  [1]

A named function passed where (sendable (-> ..)) is required is checked by its mode; the message
prints the chain that made it local (one secondary per link, pinned in test_send.ml).

  $ nl check --format text chain.nl
  chain.nl:5:56 error send/local-arrow: `f` is local: it mentions `g`, which mentions `h`, which mentions `cache : (Hashtbl.t string int)`
  chain.nl:1:37 warning lint/unbounded-global-table: a module-level table with no bound grows with the input; use Bounded.Cache or Bounded.Queue, or (lint-allow unbounded-global-table "why it is bounded")
    fix: use Bounded.Cache or Bounded.Queue
  1 errors, 1 warnings
  [1]

Module boundaries (07 §2.3, §5): a signature that declares a type sendable over a mutable record
names the field; a sig val declared (sendable (-> ..)) over a local implementation prints the
chain of free variables that made it local.

  $ nl check --format text sig.nl
  sig.nl:2:28 error send/sig-grade: `t` is declared sendable in the signature, but field `n` is mutable (G-Mut)
    fix: change the representation (no mutable field or local component), or drop sendable from the declaration
  sig.nl:4:26 error send/sig-grade: the signature declares `f : (sendable (-> int int))`, but `Cached.f` is local: it mentions `Cached.cache : (Hashtbl.t string int)`
    fix: make the implementation sendable, or weaken the declaration
  sig.nl:5:39 warning lint/unbounded-global-table: a module-level table with no bound grows with the input; use Bounded.Cache or Bounded.Queue, or (lint-allow unbounded-global-table "why it is bounded")
    fix: use Bounded.Cache or Bounded.Queue
  2 errors, 1 warnings
  [1]

Domain, Domainslib and Thread are not importable (07 §6), whether or not the .nli exists, and
neither are the libraries that expose them.

  $ nl check --format text forbidden.nl
  forbidden.nl:1:1 error send/forbidden-import: Domain is not importable; use Par (07 §6)
    fix: use Par instead (Par.with_pool, parallel, Par.map, Par.spawn)
  forbidden.nl:2:1 error send/forbidden-import: domainslib is not importable; use Par (07 §6)
    fix: use Par instead (Par.with_pool, parallel, Par.map, Par.spawn)
  2 errors, 0 warnings
  [1]

A Par operation inside a fiber blocks the domain's Eio scheduler (07 §7): a warning.

  $ nl check --format text fiber.nl
  fiber.nl:2:40 warning send/par-in-fiber: `Par.join` inside a fiber of Eio.Fiber.both blocks this domain's Eio scheduler until it finishes (07 §7)
    fix: move it out of the fiber: run it before or after the Eio.Fiber.both call
  0 errors, 1 warnings

A sendable assertion in a .nli file needs a non-empty audit (07 §8), and unsafe_sendable a
non-empty literal reason (07 §9).

  $ nl check --format text needs-audit.nl
  audit.nli:1:1 error send/missing-audit: `sendable` must be followed by a non-empty (audit "reason")
    fix: add (audit "reason") after sendable
  1 errors, 0 warnings
  [1]
  $ nl check --format text reason.nl
  reason.nl:2:22 error send/unsafe-reason: the reason of unsafe_sendable must be a non-empty string literal
    fix: give the reason as a non-empty string literal
  1 errors, 0 warnings
  [1]

Each unsafe_sendable site is counted in the summary's trust object (10 §2), and is an error under
--deny-unsafe (07 §9).

  $ nl check --format json --deterministic unsafe.nl
  {"summary":{"errors":0,"warnings":0,"suppressed":0,"trust":{"assumed":0,"nli_refined":0,"partial":0,"unsafe_sendable":1,"audited":0,"lint_allowed":0,"provenance":0},"contracts":{"fns":1,"contracted":0,"refined_types":0},"truncated":false,"ok":true}}
  $ nl check --format text unsafe.nl
  0 errors, 0 warnings (trust: 1 unsafe_sendable)
  $ nl check --format text --deny-unsafe unsafe.nl
  unsafe.nl:2:12 error send/unsafe-denied: unsafe_sendable is denied by --deny-unsafe
    fix: remove the unsafe_sendable and make the value sendable (an atomic, a mutex, or a copy)
  1 errors, 0 warnings (trust: 1 unsafe_sendable)
  [1]

The forbidden modules cannot be reached by respelling the shim path (07 §6): the path is
canonicalised (the `__` module encoding, a leading `Stdlib.`) before it is matched, and Nl_rt is
prelude-only, so a user .nli cannot re-bind Par's runtime with a plain arrow.

  $ nl check --format text shim-par.nl
  rawpar.nli:1:1 error send/forbidden-import: Nl_rt.Par.spawn is not importable; use Par (07 §6)
    fix: use Par instead (Par.with_pool, parallel, Par.map, Par.spawn)
  1 errors, 0 warnings
  [1]
  $ nl check --format text shim-domain.nl
  dom.nli:1:1 error send/forbidden-import: Domain.spawn is not importable; use Par (07 §6)
    fix: use Par instead (Par.with_pool, parallel, Par.map, Par.spawn)
  1 errors, 0 warnings
  [1]

A user .nli item whose written type mentions a checked constructor (atomic, mutex, domain_local,
Par.promise) could mint one with local contents, so it is an audited claim (07 §11 gap 2): without
sendable (audit ..) it is send/missing-audit. A shim into Atomic is forbidden outright (the prelude
Atomic is the interface), and that is the one error for atom.nli. With the audit the program checks
and the item is counted.

  $ nl check --format text shim-atomic.nl
  atom.nli:1:1 error send/forbidden-import: Atomic.make is not importable; use the prelude Atomic (07 §4.1)
    fix: use the prelude Atomic (Atomic.make, Atomic.get, Atomic.set, ..)
  1 errors, 0 warnings
  [1]
  $ nl check --format text cells-bare.nl
  cells-bare.nli:1:1 error send/missing-audit: `wrap` mentions `atomic` (a checked constructor); an imported item that builds or returns one must carry `sendable (audit "…")`
    fix: add sendable (audit "reason") after the item's other attributes, saying why the contents are sendable
  1 errors, 0 warnings
  [1]
  $ nl check --format text cells-audited.nl
  0 errors, 0 warnings (trust: 1 audited)
  $ nl audit --parallel --format text cells-audited.nl
  audit cells.nli:1:1 (val A.wrap : (-> a (atomic a))) "test"

A shim is pasted into the emitted OCaml as written, so it must be a plain dotted path or a
parenthesised operator (07 §6): a space, parentheses or an application would hide a forbidden
path from the check. Anything else is a load error of the .nli. The files shim-space-dot, shim-paren-path and
shim-applied hold "Domain .spawn", "(Domain.spawn)" and "Stdlib.Fun.id Domain.spawn".

  $ nl check --format text shim-space-dot.nl
  shim-space-dot.nli:1:33 error parse/bad-form: a shim must be a plain dotted path or a parenthesised operator (07 §6)
  1 errors, 0 warnings
  [1]
  $ nl check --format text shim-paren-path.nl
  shim-paren-path.nli:1:33 error parse/bad-form: a shim must be a plain dotted path or a parenthesised operator (07 §6)
  1 errors, 0 warnings
  [1]
  $ nl check --format text shim-applied.nl
  shim-applied.nli:1:33 error parse/bad-form: a shim must be a plain dotted path or a parenthesised operator (07 §6)
  1 errors, 0 warnings
  [1]
