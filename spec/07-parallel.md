# 07. Parallelism safety

Normative section. MUST/SHOULD/MAY as in RFC 2119. Syntax is that of 02; where this file and 02/03 disagree, 02/03 win.

## 1. Goal and guarantee

A data race is two accesses to the same non-atomic mutable location, from different domains, at least one a write, not ordered by happens-before. A well-typed nl program with no `unsafe_sendable` sites and no audited interop assertions MUST NOT have data races in its emitted OCaml. OCaml 5 gives data-race-free programs sequentially consistent semantics, so such programs are also sequentially consistent.

Rationale: OCaml 5 is memory-safe under races but does not prevent them, and agent-written code is exactly where a stray shared `ref` slips through review (01 anti-goals). The check is front-end only and needs no OxCaml. `sendable`/`local` correspond to OxCaml's `portable`/`nonportable` and `uncontended`/`contended` modes.

## 2. Grades

### 2.1 The lattice

Every type `T` has a grade `g(T)` in the two-point lattice

```
sendable  ⊑  local
```

- `local`: the value may reach domain-confined mutable state.
- `sendable`: the value may cross domains.

`T` is sendable iff `g(T) = sendable`. `⊔` is the join.

### 2.2 Rules

```
G-Base    g(int) = g(float) = g(bool) = g(char) = g(string) = g(unit) = sendable
G-Tuple   g((tuple T1 ... Tn)) = g(T1) ⊔ ... ⊔ g(Tn)
G-Data    D declared with no mutable field anywhere (variant, record, gadt):
            g((D T1 ... Tn)) = ⊔ { g(S[Ti/ai]) | S a field or constructor-argument type of D }
          computed coinductively (assume g((D a1 ... an)) = sendable while checking D's body);
          for a gadt, a GADT constructor variable is graded from the type parameters whose result
          index is that variable or contains it only under grade-reflecting constructors (tuple,
          and a type at a parameter its grade signature flows: list, option, iarray, result, a
          user type's flowing parameters); several such parameters join; any other occurrence
          (under atomic, mutex, domain_local, Par.promise, an arrow, or a non-flowing
          parameter) grades local; indices are not values
G-Mut     D has any mutable field                         ⇒ g((D ...)) = local
G-Refine  g({x : T | p}) = g(T)
G-Arrow   g((-> A ... R)) = the arrow's mode (§5)
G-Var     g(a) = sendable if a carries the constraint (sendable a), else local; a locally
            abstract type (03 §4.4) is graded as the annotation variable it stands for
G-IArray  g((iarray T)) = g(T)                            (03 §4.1)
G-Atomic  g((atomic T)) = sendable; well-formed only if T sendable
G-Mutex   g((mutex T)) = sendable, for ANY T              (§4.2)
G-Chan    g of Stream (03 §4.12), Saturn.Queue, Saturn.Stack, Saturn.Bag, Saturn.Htbl
            = sendable; creation requires sendable keys and elements (§4.3)
G-DLocal  g((domain_local T)) = sendable; well-formed only if T sendable (§4.4)
G-Pool    g(Par.pool) = sendable; g((Par.promise T)) = sendable, well-formed only if T sendable
G-Local   g(T) = local for T ∈ { (ref T'), (array T'), Bytes, Hashtbl, Buffer, Lazy,
            Weak, Ephemeron, Random.State, Eio.Switch, Eio flows and resources,
            every opaque interop type without a sendable audit (§8) }
```

The checker computes a grade signature for each type declaration once: the set of parameters whose grade flows into the result. That is what makes `(list a)` sendable exactly when `a` is. `(iarray T)` is emitted as an OCaml array behind a signature with no setters (11).

### 2.3 Writing grades

- `(sendable T)` in type position (02 §3.2) requires `g(T) = sendable`. On an arrow it fixes the arrow's mode to `sendable` (§5). On a type variable it adds the constraint `(sendable a)` to the enclosing scheme; one occurrence constrains every occurrence. On any other type it is a check (`send/not-sendable-type` if it fails).
- In a `sig`: `(type t sendable)` declares abstract `t` sendable; `(type (box a) sendable)` declares `(box a)` sendable iff `a` is. An abstract type with no grade is `local` to clients.
- The checker MUST verify that the implementation's grade, computed by §2.2, is ⊑ the declared grade, and MUST report the field or constructor that violates it (`send/sig-grade`). Clients see only the declared grade. Functor parameters work the same way.

## 3. No exceptions cross domains

nl has no exceptions (03 §6). An OCaml exception escaping an interop call aborts the process (03 §6.2). `Domainslib.Task.await` re-raises a task's exception in the awaiting domain; under nl semantics that re-raise is therefore an abort, never a value transfer, so exception payloads need no sendable rule.

## 4. Mutable state

Mutation is allowed and domain-confined by default. `ref`, mutable fields, `array` and `Hashtbl` work normally in single-domain code, including Eio fibers. Mutable state crosses domains only through the four mechanisms below.

### 4.1 Atomics

```
(val Atomic.make : (-> (sendable a) (atomic a)))
(val Atomic.get : (-> (atomic a) a))
(val Atomic.set : (-> (atomic a) (sendable a) unit))
(val Atomic.exchange : (-> (atomic a) (sendable a) a))
(val Atomic.compare_and_set : (-> (atomic a) (sendable a) (sendable a) bool))
(val Atomic.incr : (-> (atomic int) unit))
(val Atomic.decr : (-> (atomic int) unit))
(val Atomic.fetch_and_add : (-> (atomic int) int int))
```

`compare_and_set` compares physically, as OCaml's does. Contents MUST be sendable because every `get` hands the value to whichever domain asks.

### 4.2 Mutex: guarded contents may be non-sendable

```
(val Mutex.new : (-> (?level : {l : int | (> l 0)}) (sendable (-> unit a)) (mutex a)))
(val Mutex.with_lock : (-> (mutex a) (sendable (-> a (sendable r))) r))
(val Mutex.swap_lock : (-> (mutex a) (sendable (-> a (tuple a (sendable r)))) r))
```

Invariant: the mutable state reachable from a mutex's contents is reachable only inside a critical section on that mutex.

The hole is aliasing: if `Mutex.new` took an existing value, the creator could keep it and mutate it outside the lock. Options considered:

| Option | Soundness | Cost | Verdict |
|---|---|---|---|
| (a) Contents built by a sendable thunk; bodies sendable with sendable results | Sound: a sendable closure captures only sendable values, so every non-sendable value it touches was allocated inside it or is the guarded contents | One rule, reusing capture analysis | Chosen for v0 |
| (b) Linear or unique move-in (Pony `iso`, Rust move, OxCaml `unique`) | Sound, more expressive | A uniqueness system in HM; changes errors everywhere | Not in v0 (09 §3.18) |
| (c) Sendable contents only | Sound | A mutex then guards an immutable cell; `Hashtbl` caches become impossible | Too weak |

The same rule closes the exits. The body cannot return the contents (`r` sendable, `send/lock-escape`). It cannot store them in a captured cell, because it captures nothing local. Atomics, channels, Saturn structures, domain-local storage and fiber-local keys all reject non-sendable contents. Exceptions do not exist.

A generic helper over a mutexed table returns or captures a type variable of the fn, which is G-Var local (§2.2), so `send/lock-escape` and `send/unsendable-capture` offer `(sendable a)` on its written occurrence. Written once, it constrains every occurrence, and each instantiation is then checked: `(fn lookup ((c : (mutex (Hashtbl.t (sendable k) (sendable v)))) (key : k)) : (option v) (Mutex.with_lock c (lambda (tbl) (Hashtbl.find? tbl key))))`.

Condition variables are not provided in v0; they would follow the same body rule.

**Lock levels**. A mutex may declare a positive integer level at construction, `(Mutex.new ~level:20 thunk)`; without `~level` it is unlevelled. One integer space serves the whole program; number the locks by the order they may nest and leave gaps (10, 20, 30). The rule: a levelled lock taken inside a levelled lock section must have a strictly greater level than the section's, so every nest is an increasing sequence of one total order and cannot deadlock through its levelled locks. Two checks enforce it.

- *Static, `send/lock-order`* (error, Send, not suppressible; 10 §4). A level is known only for a top-level `val` of the same file initialised by a direct `Mutex.new ~level:N` with a positive int literal `N`, and for a `let` binder, by spelling, when every binder of that spelling in the file is a `let` at the same literal. A parameter, a record field, a tuple component, a mutex of another module, a non-literal level or a spelling bound twice with different levels is unknown, and the check reports nothing for an unknown level. The check reads the section's *run path*, narrower than the lock body of the lints (below): the section's body expressions not under a lambda literal, plus the bodies (again not under a lambda literal) of same-file named functions called (fully applied, or completed by the lock) in head position and bound to a lambda literal, plus the body argument of a nested lock. A lambda the body only defines, and a function it only passes as a value, are not on the run path. For every inner lock call on the run path with `li <= lo` (the same mutex included, a self-deadlock) it reports once per (section, call) pair.
- *Runtime, `Nl_rt.Guard`.* The shim behind `(mutex a)` keeps a per-domain stack of the levels held (`Domain.DLS`); a levelled `with_lock` or `swap_lock` whose level is not greater than the top of the stack raises `Nl_rt.Guard.Lock_order` before touching the mutex, and an unlevelled lock neither reads nor pushes. The stack is popped when the section ends, by a normal return or an exception. Per-domain is exact: a lock body is sendable, so it holds no Eio suspension point and runs to completion before any other fiber of its domain; a `Par` task runs on another domain with its own stack. The static check is the early answer for the shapes the walk sees; the runtime check covers the rest (parameters, fields, other modules, a lock called through a function the walk does not follow).

`Lock_order` is an ordinary OCaml exception carrying the message "nl: lock order: level 10 taken inside a level 20 section (levels must strictly increase)", not the `abort` path (`Guard` is below `Nl_rt`): uncaught it ends the program with exit code 2 and `Fatal error: exception Nl_rt__Guard.Lock_order("nl: lock order: …")` on stderr; a test child reports it as "exception: …"; a `(catch)` `.nli` wrapper around the call turns it into that wrapper's `None` or `Error`. Which exact lint and error fire where levels are unknown is in `lint/nested-lock` (10 §4).

An Eio call inside a `Mutex.with_lock` body is rejected like any Eio call in a sendable closure (`send/unsendable-capture`); the hint is "do IO outside `Mutex.with_lock`; the lock body is sendable", not "before and after `Par.with_pool`"; an Eio capture in a `Par.with_pool` body keeps "do IO before and after Par.with_pool". When the second section of a read-then-write cache fill stores what an I/O call computed, the shape is `Eio.Flight.get` (03 §4.12), not two sections: the first caller to miss computes outside any lock and the others wait for that one result (`examples/state-flight.nl`). The Flight's internal guard holds no user code but the sendable weight function and never suspends; `compute` and every other user callback run outside it. Nesting is one-way: a sendable weight may call `Mutex.with_lock` inside the guard, but no lock body can reach a Flight (every `Eio.Flight` item is `Eio`-local, so refused there), so no cycle forms.

**What a lock body is** (the unit of the lock lints and of `send/par-in-lock`). The body of a `Mutex.with_lock` or `Mutex.swap_lock` call (recognised by the resolved prelude name, so `(open Mutex)` does not hide it) is its function argument: a lambda, or a named function of the same file. A lock body is that expression plus, transitively, the bodies of the same-file named functions referenced from it. A function of another module or a prelude function is opaque. The walk has two documented misses: a function-typed parameter called from the body (the callee is not known), and a function reached through tuple or record destructuring. A lambda the body only defines and does not call is counted as reachable (over-approximation). The lock itself must be applied directly to the mutex and the body: an alias or partial application is refused (`send/lock-not-applied`, error), so every lock section is visible to the walk.

`Par.spawn`, `Par.join`, `Par.map`, `Par.for`, `Par.reduce`, `Par.with_pool` and the `(parallel …)` form inside a lock body are `send/par-in-lock` (error): a task that takes the same mutex deadlocks, so start and join tasks outside the lock. `Par.Dls.*` is not reported. The lock-body walk also feeds `lint/nested-lock` and `lint/split-critical-section` (§12).

### 4.3 Channels and Saturn

The plain prelude module `Stream` (03 §4.12: `Stream.make`, `try-add?`, `try-take?`, `length`), `Saturn.Queue`, `Saturn.Stack`, `Saturn.Htbl` and `Saturn.Bag` are bound by prelude `.nli` signatures (11 §6) whose types are audited `sendable` and whose creation functions constrain element and key types with `(sendable a)`. A stream is created only by `Stream.make`; the suspending `Eio.Stream.add` and `Eio.Stream.take` operate on it and are `Eio`-local (§4.2). Two more audited sendable prelude types follow the same rule (03 §4.13): `Quota.t` (an `Atomic.t int` updated by compare-and-set, never negative; a `(paid n)` call is allowed in a sendable callback, since the wrapper only spends from it) and `Eio.Disk.t` (an index under an internal unlevelled guard, files read, written and deleted outside it; every `Eio.Disk` item is `Eio`-local, so a lock body cannot use one, §4.2). Ownership-transferring sends of non-sendable values (Swift `sending`, Pony `iso`) are not in v0, nor is option (b).

### 4.4 Domain-local storage

```
(val Par.Dls.new : (-> (sendable (-> unit (sendable a))) (domain_local a)))
(val Par.Dls.get : (-> (domain_local a) a))
(val Par.Dls.set : (-> (domain_local a) (sendable a) unit))
```

`(domain_local T)` wraps `Domain.DLS.key`. `T` MUST be sendable. The initialiser runs once in each domain, so it MUST be sendable.

**Why two points suffice.** A three-point lattice (`isolated ⊑ sendable ⊑ local`) would be needed for one leak only: with non-sendable DLS contents, a lock body could run `(Par.Dls.set k tbl)` and keep the guarded table reachable from a domain-local slot after the lock is released, so lock bodies would need a stronger mode, `isolated`, that forbade reaching DLS. Once DLS contents MUST be sendable, `(Par.Dls.set k tbl)` with a non-sendable `tbl` is ill-typed in every context, and every remaining route out of a sendable closure (return value, captured cell, atomic, channel, DLS, fiber key) already demands sendable contents. `isolated` and `sendable` therefore coincide. The price is that per-domain scratch state of non-sendable data is not expressible in v0 (Close tradeoff 2).

## 5. Arrow modes and capture analysis

Every arrow type has a mode φ ∈ {`sendable`, `local`}. Mode variables belong to the HM(X) upgrade path (§5.2).

- `(sendable (-> A ... R))` has mode `sendable` everywhere.
- A plain `(-> A ... R)` in a top-level `fn` or `val` annotation, a field or an annotation is `local` where it is read, and an arrow nested in an inferred type is `local` (§5.2). A parameter of plain arrow type is therefore `local` inside the body, while callers may pass either mode (subsumption).
- A plain `(-> A ... R)` in a `sig` item or a `.nli` item means `local` (Close tradeoff 5).

### 5.1 Closures

```
            φ ⊒ ⊔ { m(y) | y ∈ fv(e) \ {x1 ... xn} }
  ─────────────────────────────────────────────────────── T-Fn
   Γ ⊢ (lambda (x1 ... xn) e) : (-> A1 ... An R) with mode φ

  m(y) = g(Γ(y))        for local binders and parameters
  m(y) = mode(y)        for top-level bindings and prelude or interop functions
```

Argument types do not affect the mode: a sendable closure may take a non-sendable argument (the guarded contents in §4.2).

**Free variables include top-level bindings.** A top-level `(val cache : (Hashtbl.t string int) (Hashtbl.create 16))` has grade `local`. A top-level `fn`'s mode is the join over its own body. Within each recursive group (03 §2.1) modes are the least solution in the order `sendable ⊑ local`: start every member at `sendable`, raise to `local` on any local free variable, iterate to stability. Any closure that mentions a local binding, directly or through other functions, is therefore `local`. Without a `sig`, a module exports the inferred modes; with a `sig`, §5 defaulting applies and the implementation's mode MUST be ⊑ the declared one.

**Partial application.** Arrows are curried (03 §2.1). `(f e1 ... ek)` with fewer than all arguments is a closure over `f` and the supplied arguments: its mode is `mode(f) ⊔ g(e1) ⊔ ... ⊔ g(ek)`. So `(sendable (-> A B R))` constrains the outer closure; the closure returned after supplying an `A` is sendable iff `A` is.

### 5.2 Subsumption and inference

An arrow of mode φ is a subtype of the same arrow with mode ψ when φ ⊑ ψ. Modes are contravariant in arguments and covariant in results, and a `(sendable (-> ...))` demand written on an argument MUST be present on both sides of a flow or on neither. Grades are erased; no runtime evidence is passed.

**The mode analysis is annotation-driven.** Modes are not inferred inside HM. A separate pass over the typed tree gives every expression a moded type, its type with a mode on each arrow and the `(sendable a)` flag on each variable. Moded types come from written types (fn parameters and results, `val`s, fields and constructor arguments, `sig` and `.nli` items, annotations, written aliases expanded) and are computed for closures (by captures, §5.1), partial applications and let-bound values. Everywhere else an arrow nested in an inferred type is `local`, and a type variable carries no flag. At every flow point of 06 §7.4 (a call argument, a result, a record field or constructor argument, an `option`, list or tuple component, a cell, `set!`, a record update, an annotation, a `parallel` branch) the value's moded type MUST be a subtype of the target's. `(: e (sendable T))` checks `e`, then `e` is assumed to have that type. Each consequence below is a rejection that HM(X) would not make; the analysis never accepts a program that HM(X) rejects.
- A parameter of a top-level `fn` whose written type is a plain arrow is `local` in the body. Callers may still pass either mode. A body that needs the parameter sendable writes `(sendable (-> ...))`.
- A value carrying a demand (`(Par.spawn pool)`, a function with a `(sendable (-> ...))` parameter, a primitive whose scheme has `(sendable a)`) cannot flow to a position that cannot carry the demand: a type variable, an inferred position or a plain arrow. `(List.map (Par.spawn pool) thunks)`, `(id (Par.spawn pool))` and `(run (Par.spawn pool))` with a plain-arrow parameter are `send/mode-mismatch`. Annotate the parameter `(sendable (-> ...))`, or apply the function directly.
- The type variables a `let` binding generalises are rigid inside its initialiser, like a top-level `fn`'s: `(let ((mk (lambda (x) (Atomic.make x)))) ..)` is `send/not-sendable-type` until `x` has a concrete type or the wrapper becomes a top-level `fn` with `(sendable a)`. A variable no binding generalises (left free by inference) is sendable.
- A cell's contents are invariant: a value holding sendable functions in a `ref`, an `array` or a mutable field cannot flow where the cell is described as holding local ones.

The upgrade path is HM(X)-style inference: constraints `φ ⊑ ψ` and `(sendable a)` stay attached to let-bound schemes and are discharged at instantiation, which keeps inference principal and decidable on this finite lattice. It accepts every program the mode analysis accepts.

## 6. The pool capability and domain-crossing primitives

Parallelism is a capability (03 §8). There is no global pool.

```
(val Par.with_pool : (-> Eio.env (n : {n : int | (<= 1 n)}) (sendable (-> Par.pool (sendable a))) a))
```

`(Par.with_pool env n (lambda ((pool : Par.pool)) body))` creates a pool of `n` domains including the caller, runs `body`, and tears the pool down on exit. The body MUST be `sendable` and its result sendable: Domainslib may resume the body on another domain after an `await`, where Eio's effects are unhandled, so the body MUST NOT capture `env` or any Eio capability (03 §8). Do IO before and after `with_pool`. It is normally called in `main`; requiring `env` means only code holding the root capability can create pools. `Par.pool` is sendable, so nested parallel code may capture it.

The domain-crossing primitives are the only places `sendable` is required:

| Primitive | Requirement |
|---|---|
| `(parallel pool (a e1) (b e2) ... body)` | each `ei` is checked as the body of a `(lambda ((u : unit)) ei)` of mode `sendable`; each `ei : Ti` with `Ti` sendable; `body` uses `a`, `b`, ... freely and runs on the calling domain |
| `(Par.map pool f xs)` | `f : (sendable (-> (sendable a) (sendable b)))`, `xs : (list a)`; result `(list b)` |
| `(Par.for pool lo hi f)` | `f : (sendable (-> {i : int \| (and (<= lo i) (< i hi))} unit))`; half-open `[lo, hi)` (03 §8); no iteration if `(>= lo hi)` |
| `(Par.reduce pool f z xs)` | `f : (sendable (-> (sendable b) b b))`, `z : b`, `xs : (list b)` |
| `(Par.spawn pool f)` | `f : (sendable (-> unit (sendable a)))`; result `(Par.promise a)` |
| `(Par.join pool p)` | `p : (Par.promise a)`; result `a` |

The index refinement on `Par.for` is discharged by 06; it is what lets `Array.get!`/`Iarray.get!` in a parallel body prove its bounds.

The OCaml modules `Domain`, `Domainslib`, `Thread`, `Eio.Domain_manager` and `Eio.Executor_pool` MUST NOT be importable from nl (`send/forbidden-import`), however the path is spelled: a `(shim "..")` or implied OCaml path in a user `.nli` is canonicalised before it is matched (the `__` module encoding is split, so `Stdlib__Domain` is `Stdlib.Domain`, and a leading `Stdlib.` is dropped). A shim is a plain dotted path or a parenthesised operator (`Stdlib.( + )`); anything else is a load error of the `.nli` (`parse/bad-form`), so no spelling hides a path from that match. The runtime modules `Nl_rt` and `Nl_rt_eio` are prelude-only: a user `.nli` MUST NOT shim into them either. The `Par` primitives are their only interface. A user `.nli` MUST NOT shim into `Nl_rt_regex`, `Re`, `Str`, `Pcre`, `Pcre2`, `Re2`, `Re_perl`, `Re_pcre`, `Re_posix`, `Re_str`, `Re_emacs` or `Re_glob` either: each parses pattern text at run time, and `Regex` is their only interface (03 §4.14). `Atomic` and `Obj` are forbidden heads too. Systhreads are not exposed in v0.

## 7. Eio fibers

Fibers run on one domain and are scheduled cooperatively, so two fibers never access memory at the same instant. `Eio.Fiber.both`, `Eio.Fiber.fork`, `Eio.Fiber.all`, `Eio.Fiber.map`, `Eio.Clock.with-timeout?` and `Eio.Switch.run` are typed with plain arrows and do not require sendable. Every item of the prelude module `Eio`, and every prelude item carrying `(effect ambient)`, has mode `local` (by module identity, not by spelling); all other prelude items are sendable (§8), so an Eio call inside a `Par.with_pool` body, a task or a `parallel` branch is rejected through the ordinary capture and arrow rules, with the message naming the Eio item. The checker distinguishes the two cases purely by primitive identity: only §6 primitives require `sendable`; every other higher-order function accepts `local` arrows.

Interleaving at yield points can still cause logical races (§12). Eio fiber-local keys MUST hold sendable contents, for the same reason as DLS (§4.4). `parallel` and the `Par` operations block the calling domain's Eio scheduler; the compiler SHOULD warn (`send/par-in-fiber`) when one occurs lexically inside a function passed to an `Eio.Fiber` primitive or to `Eio.Clock.with-timeout?`.

## 8. Interop

Interop signatures are `.nli` files imported with `(import Module.Name (ocaml "file.nli"))` (02 §3.1, 11 §6).

- `(type t opaque)` has grade `local`. Raising it requires an audited assertion: `(type t opaque sendable (audit "..."))`; for a parametric type, sendable iff its parameters are.
- Interop functions default to mode `local`, because OCaml code may touch hidden global state. `(val f : T sendable (audit "..."))` is required before `f` can be used in sendable code. In a `.nli`, a sendable type or function without a non-empty audit string is `send/missing-audit`.
- nl's own prelude bindings ship pre-audited.

## 9. Escape hatch

`(unsafe_sendable e "reason")` (02 §3.3) has the same type as `e`. There is no wrapper type. The assumption attaches to the occurrence:
- if `e` has an arrow type, the expression's arrow has mode `sendable`;
- a binder bound directly by `(let ((y (unsafe_sendable e "r"))) ...)` is assumed: capture analysis takes `m(y) = sendable`;
- a `(sendable ...)` constraint on the expression's type is waived where the expression appears directly as an argument.

Assumption does not propagate through further aliasing (`(let ((z y)) ...)` makes `z` ordinary), which is conservative. `"reason"` MUST be a string literal that is not empty or only whitespace (`send/unsafe-reason`). Emission is the identity, with a comment. Every build MUST report the counts of `unsafe_sendable` sites and audited assertions in the summary line (`trust` object, as in 06 §8). `nl audit --parallel` MUST list every site and every `sendable (audit ...)` with location, type and reason. `--deny-unsafe` turns each site into `send/unsafe-denied`.

## 10. Emission

The typing rules in this file are normative. The runtime (`Nl_rt.Par`, `Nl_rt.Guard`, the `with_pool` signature, `Par.map` never calling `f` on the caller, every `parallel` branch via `async`, the deterministic tree `Par.reduce`, no nested `Task.run`) is specified in 11 §4, which is normative where this section differs from it. In particular 11 §4 gives the emission of `parallel` (`Nl_rt.Par.async`/`await`, the pool bound once) and the runtime's `async`, `await`, `spawn`, `join` and `Dls`.

### 10.1 Runtime sketch

The emitter MUST produce plain OCaml calling the runtime modules `Nl_rt.Par` and `Nl_rt.Guard`, with the pool passed explicitly. Each `parallel` form and each `Par.*`/`Mutex.*` call SHOULD carry a `(* nl: file:line *)` comment under a `--debug-markers` flag; that flag is not provided in v0 (09 §3.18), so no markers are emitted. The runtime code is in 11 §4 (`Par`: `with_pool`, `map`, `for_`, `reduce`, `async`, `await`, `spawn`, `join`, `Dls`) and 11 §4 `Guard` (`create`, `with_lock`, `swap_lock`); it is not repeated here.

`Nl_rt.Par.map` (11 §4) MUST NOT use `Obj.magic`; it fills an option array inside the parallel section and never calls `f` on the calling domain outside it. Disjoint index writes to `dst` are not races, and `parallel_for` returning orders them before the array is read back. `parallel_for` takes the pool last in domainslib 0.5.2. `Task.run` is installed by `with_pool` only (11 §4), so `Par` calls inside tasks call `async`/`await`/`parallel_for` directly; there is no `in_task` flag.

| nl | emitted |
|---|---|
| `(Par.with_pool env n k)` | `Nl_rt.Par.with_pool env n k` (`env` is ignored at runtime, 11 §4) |
| `(parallel pool (a e1) (b e2) body)` | `let p = pool in let p1 = Nl_rt.Par.async p (fun () -> e1) in let p2 = .. in let a = Nl_rt.Par.await p p1 in let b = .. in body` (11 §4) |
| `(Par.map pool f xs)` | `Nl_rt.Par.map pool f xs` |
| `(Par.for pool lo hi f)` | `Nl_rt.Par.for_ pool lo hi f` |
| `(Par.reduce pool f z xs)` | `Nl_rt.Par.reduce pool f z xs` |
| `(Par.spawn pool f)` / `(Par.join pool p)` | `Nl_rt.Par.spawn pool f` / `Nl_rt.Par.join pool p` |
| `(Atomic.make v)`, `(Atomic.incr c)`, ... | `Atomic.make v`, `Atomic.incr c`, ... (direct) |
| `(Mutex.new th)`, `(Mutex.with_lock m f)`, `(Mutex.swap_lock m f)` | `Nl_rt.Guard.create th`, `Nl_rt.Guard.with_lock m f`, `Nl_rt.Guard.swap_lock m f` |
| `(mutex T)`, `(domain_local T)` | `T Nl_rt.Guard.t`, `T Domain.DLS.key` |
| `(unsafe_sendable e "r")` | `(* nl: UNSAFE_SENDABLE: r *) e` |

Emitted names follow 11 §5 (`for` and `new` are OCaml keywords, hence `for_`, `new_`). Grades and modes are erased and cost nothing at runtime.

## 11. Soundness sketch

Invariant: at every step each non-atomic mutable location ℓ is in one of three states. (i) Owned by exactly one domain D: only D's stack and D's `local` closures reach ℓ. (ii) Guarded by exactly one mutex M: only M's contents reach ℓ. (iii) Internal to a synchronised structure in the trusted computing base (`Atomic`, `Stdlib.Mutex`, Saturn, `Eio.Stream`, `Domain.DLS`, `Nl_rt`).

1. Grade soundness. A sendable value reaches no owned location, except through `mutex` or the structures in (iii). By induction on §2.2, coinduction for recursive types.
2. Crossing. The §6 primitives move only sendable values between domains: captures, arguments and results. No exception value crosses (§3). A task therefore starts owning nothing its parent owns. DLS slots hold only sendable values.
3. Lock bodies. A sendable body starts with its own fresh allocations plus the guarded contents, both temporarily owned by the locking domain. It can export only sendable values, and every stash route requires sendable contents (§4.4). Every guarded location returns to state (ii) on exit. `Stdlib.Mutex` supplies the happens-before edges.
4. Local steps. No other primitive moves a location between owners.

By 1-4, no two domains access an owned or guarded location without ordering: data-race freedom, and OCaml 5's DRF-SC theorem gives sequential consistency. Mechanisation SHOULD adapt "Data Race Freedom à la Mode" (POPL '25) to this two-point lattice.

Known gaps, stated explicitly:
1. `unsafe_sendable` sites and `sendable (audit ...)` assertions are trusted, not checked.
2. Interop OCaml code is trusted to have its declared mode. Its exceptions abort (03 §6.2). Its declared *types* are not trusted where they mention a checked constructor: a user `.nli` item (`val` or `type`) whose written type mentions `atomic`, `mutex`, `domain_local` or `Par.promise` anywhere could build one with local contents, so it MUST carry `sendable (audit "…")` (`send/missing-audit` otherwise) and is counted in `trust.audited`; a user `.nli` MUST NOT shim into `Atomic` (§6 canonicalisation), the prelude `Atomic` being the interface.
3. The stdlib `Lazy` is `local`. Concurrent `Lazy.force` raises, which would abort. The prelude `Lazy.cell` (03 §4.12) is the sendable once-cell: a `Stdlib.Mutex`-guarded cell whose thunk is sendable.
4. `Weak` and `Ephemeron` are `local` and not exposed for parallel use.
5. `Obj` and `Marshal` are not exposed. `Nl_rt` uses no `Obj.magic`.
6. Finalisers (`Gc.finalise`) MUST take sendable closures; they run at arbitrary allocation points and that re-entrancy is not modelled.
7. Stdlib globals: global-state `Random` is not bound (03 §8); `Random.State.t` is `local`. `Hashtbl.randomize` is global and MUST be called only before the first `Par.with_pool`. `at_exit` and `Sys.signal` are ambient (`(effect ambient)`), their closures MUST be sendable, and signal re-entry at poll points is not modelled. User `Format` formatters are `local`. `Str` is not exposed.
8. `Bigarray` memory shared outside OCaml (mmap, C) is outside the model.
9. Tasks interleaved on one domain: an `await` may run another task on the same domain, so two tasks may overwrite each other's DLS slot. That is a logical race, not a data race.
10. `Atomic.compare_and_set` compares physically. That is semantic, not a race.
11. A pool used after its `Par.with_pool` returns makes domainslib raise, which aborts. Memory-safe.

## 12. Out of scope: deadlocks and logical races

v0 makes no guarantee about deadlock, livelock, starvation, ordering bugs between fibers, or the result of `Par.reduce` with a non-associative `f`. A `Par.spawn` task not joined before `with_pool` returns may be dropped by the pool's teardown: its effects can be lost (a logical effect loss, not a race). Four checks exist for the lock shapes that cause the common failures. A `Par` operation or `(parallel …)` form inside a lock body is an error, `send/par-in-lock` (§4.2). A lock call inside another lock body, in its reachable expressions (§4.2), is the warning `lint/nested-lock` unless both locks have declared levels that increase (silent) or do not (then `send/lock-order`, an error, on the run path; §4.2): two callers taking two unlevelled locks in opposite orders deadlock, and there is no declared order, so the warning asks for levels. Two sections on the same mutex in one function where the first section's result decides the second (a binder of it free in the second section, or the second inside a `match` or `if` on it) is the warning `lint/split-critical-section`: another caller can interleave between them (check-then-act); one `Mutex.swap_lock` does both. The fourth is `send/lock-order` (error, not suppressible): a levelled lock on the run path of a levelled section whose level is not greater than the section's (§4.2). Both lints are default on and suppressible with `(lint-allow NAME "reason")` on the enclosing `fn` or `val` (10 §4). An Eio suspension point in a lock body is already refused by mode (`send/unsendable-capture`, §4.2).

Out of scope even with lock levels (§4.2): levels in types and `.nli` signatures, levels on `Semaphore`, `Lazy` and `Stream`, a level on a lock whose neighbour is unlevelled (unknown; the warning stands), deadlock freedom for unlevelled locks (09 §3.10), and atomicity across functions (the split lint is intraprocedural: sections in two functions, and a mutex reached through an alias `(let ((m2 m)) …)`, are missed). A race on a `Par.spawn` task's effect, and starvation, are not analysed.

## 13. Worked examples

### E1. Parallel map over an immutable list

```
(fn score ((s : string)) : int (String.length s))

(fn main ((env : Eio.env)) : unit
  (let ((ws ["alpha" "beta" "gamma"])
        (total (Par.with_pool env 4
                 (lambda ((pool : Par.pool))
                   (List.fold_left + 0 (Par.map pool score ws))))))
    (Eio.Flow.copy_string (Int.to_string total) (Eio.Stdenv.stdout env))))
```

`score` has mode `sendable` (its body mentions only `String.length`); `string` and `int` are sendable. The `Par.map` call emits `Nl_rt.Par.map pool score ws`.

### E2. Counter with an atomic

```
(fn count-evens ((pool : Par.pool) (xs : (iarray int))) : int
  (let ((c (Atomic.make 0)))
    (do
      (Par.for pool 0 (Iarray.length xs)
        (lambda (i) (when (= (mod (Iarray.get! xs i) 2) 0) (Atomic.incr c))))
      (Atomic.get c))))
```

The closure captures `xs : (iarray int)` and `c : (atomic int)`, both sendable, so its mode is `sendable`. The index refinement from `Par.for` proves the bounds of `Iarray.get!` (06 §6).

### E3. Shared cache behind a mutex, holding non-sendable contents

```
(fn expensive ((k : string)) : int (* 2 (String.length k)))

(fn make-cache ((u : unit)) : (mutex (Hashtbl.t string int))
  (Mutex.new (lambda ((u : unit)) (Hashtbl.create 64))))

(fn lookup-or-compute ((cache : (mutex (Hashtbl.t string int))) (k : string)) : int
  (Mutex.with_lock cache
    (lambda (tbl)
      (match (Hashtbl.find? tbl k)
        ((Some v) v)
        (None (let ((v (expensive k))) (do (Hashtbl.replace tbl k v) v)))))))

(fn main ((env : Eio.env)) : unit
  (let ((sum (Par.with_pool env 2
               (lambda ((pool : Par.pool))
                 (let ((c (make-cache ())))
                   (parallel pool
                     (a (lookup-or-compute c "x"))
                     (b (lookup-or-compute c "y"))
                     (+ a b)))))))
    (Eio.Flow.copy_string (Int.to_string sum) (Eio.Stdenv.stdout env))))
```

The table is built inside the thunk `Mutex.new` runs, so no other reference to it exists. `(mutex (Hashtbl.t string int))` is sendable, so both branches may capture `c`. The lock body captures only `k : string`; its result `int` is sendable. Emits `Nl_rt.Guard.with_lock cache (fun tbl -> match Hashtbl.find_opt tbl k with ...)` (`Hashtbl.find?` is the prelude name of `Hashtbl.find_opt`).

### E4. Rejected: a captured `ref`

```
(fn racy ((pool : Par.pool)) : int
  (let ((total (ref 0)))
    (parallel pool
      (a (set! total (+ (deref total) 1)))
      (b (set! total (+ (deref total) 1)))
      (deref total))))
```

```json
{"schema":1,"code":"send/unsendable-capture","severity":"error",
 "message":"parallel branches a and b capture total : (ref int), which is local",
 "explanation":"A parallel branch runs on another domain, so everything it captures must be sendable; (ref a) is always local.",
 "span":{"file":"racy.nl","start":94,"end":99,"line":4,"col":16,"end_line":4,"end_col":21,"path":[0,5,2,2,1,1]},
 "secondary":[{"span":{"file":"racy.nl","start":44,"end":49,"line":2,"col":10,"end_line":2,"end_col":15,"path":[0,5,1,0,0]},
               "label":"total bound here with grade local (G-Local)"}],
 "expected":"branch closure of mode sendable","actual":"branch closure of mode local",
 "env":[{"name":"total","type":"(ref int)"},{"name":"pool","type":"Par.pool"}],
 "unsafe_sites":[
  {"span":{"file":"racy.nl","start":94,"end":99,"line":4,"col":16,"end_line":4,"end_col":21,"path":[0,5,2,2,1,1]},"type":"(ref int)","reason":"captured by branch a"},
  {"span":{"file":"racy.nl","start":137,"end":142,"line":5,"col":16,"end_line":5,"end_col":21,"path":[0,5,2,3,1,1]},"type":"(ref int)","reason":"captured by branch b"}],
 "fixes":[
  {"title":"return values from the branches and combine them in the body","applicability":"maybe","class":"local",
   "edits":[{"file":"racy.nl","path":[0,5,2],"replace":"(parallel pool (a 1) (b 1) (+ a b))"}]},
  {"title":"use an atomic: (Atomic.make 0), (Atomic.incr total), (Atomic.get total)","applicability":"hint","class":"structural","edits":[]}],
 "related":{"doc":"nl-docs#send/unsendable-capture","see":["send/not-sendable-type"]},
 "root_cause_id":"a27fd6"}
```

### E5. Rejected: leaking guarded contents

```
(fn leak ((m : (mutex (Hashtbl.t string int)))) : (Hashtbl.t string int)
  (Mutex.with_lock m (lambda (tbl) tbl)))
```

`send/lock-escape`: the body's result `(Hashtbl.t string int)` is local, but `with_lock` requires `(sendable r)`; the invariant of §4.2 forbids guarded contents outside the lock. Fixes (maybe): return a sendable projection, `(Hashtbl.length tbl)`, or a frozen copy, `(Hashtbl.to-list tbl)`.

A body that tries `(Par.Dls.set k tbl)` instead fails with `send/not-sendable-type`: `Par.Dls.set` requires `(sendable a)` and `a` is `(Hashtbl.t string int)`. This is the leak a separate `isolated` mode would otherwise exist to catch (§4.4).

### E6. Interop with opaque OCaml types

`zarith.nli`, then `sqlite3.nli`, whose `db` is local by the opaque default, then the program that imports both:

```
(type t opaque sendable (audit "Zarith Z.t is immutable; all operations allocate fresh values"))
(val of_int : (-> int t) sendable (audit "pure; no global state"))
(val mul : (-> t t t) sendable (audit "pure; no global state"))
```

```
(type db opaque)
(val db_open : (-> string db) (effect ambient) sendable (audit "opens a fresh connection; binding keeps no OCaml globals"))
(val exec : (-> db string unit) (effect ambient) sendable (audit "sqlite3 in serialized mode; binding keeps no OCaml globals"))
```

```
(import Z (ocaml "zarith.nli"))
(import Sqlite3 (ocaml "sqlite3.nli"))

(fn prod-range ((lo : nat) (hi : {h : int | (<= lo h)})) : Z.t
  (decreases (- hi lo))
  (if (= lo hi)
      (Z.of_int lo)
      (Z.mul (Z.of_int lo) (prod-range (+ lo 1) hi))))

(fn fact-par ((pool : Par.pool) (n : {n : int | (<= 2 n)})) : Z.t
  (parallel pool
    (lo (prod-range 1 (/ n 2)))
    (hi (prod-range (+ (/ n 2) 1) n))
    (Z.mul lo hi)))

(fn bad ((pool : Par.pool) (db : Sqlite3.db)) : (Par.promise unit)
  (Par.spawn pool (lambda ((u : unit)) (Sqlite3.exec db "select 1"))))
```

`nat` is the alias of 06 §13. `fact-par` is accepted: `prod-range` has mode `sendable` (it uses `Z.mul`, sendable by audit) and `Z.t` is sendable. `bad` is rejected with `send/unsendable-capture`: the closure captures `db : Sqlite3.db`, local by the opaque default. Fixes: open the connection inside the spawned closure (possible only because `db_open` is audited sendable; `--strict` still reports it as ambient), or build it under a mutex, `(Mutex.new (lambda ((u : unit)) (Sqlite3.db_open path)))`, and use it via `Mutex.with_lock`. Without the audits on `db_open` and `exec`, both fixes would fail with `send/local-arrow`. `nl audit --parallel` lists the five `audit` lines of this example.

### E7. Fibers need no sendable

```
(fn fibers ((u : unit)) : int
  (let ((n (ref 0)))
    (do
      (Eio.Fiber.both (lambda ((u : unit)) (set! n (+ (deref n) 1)))
                      (lambda ((u : unit)) (set! n (+ (deref n) 1))))
      (deref n))))
```

Accepted: both fibers run on the same domain and are scheduled cooperatively, and `Eio.Fiber.both` takes plain arrows (§7).

## 14. Close tradeoffs

1. **Mutex option (a) against (c) plus Saturn.** `Saturn.Htbl` covers most shared caches lock-free and needs no body rule. (a) wins because it lets ordinary sequential code (`Hashtbl`, `Buffer`, mutable records), which is what agents most often write, be shared as written.
2. **Two-point lattice.** Requiring sendable DLS contents removes `isolated` and keeps the rules one-dimensional for agents, but rules out per-domain scratch state of non-sendable data (a per-worker `Buffer` or `Hashtbl`). Allowing it would reintroduce the third point.
3. **Interop functions default to `local`.** Safe but noisy; the alternative is to trust them and lint. Safe is chosen because reviewers are agents, and they will not notice a hidden global.
4. **`unsafe_sendable` without a wrapper type.** The assumption is attached to the occurrence and to direct `let` binders, so it stays syntactically visible at the use and needs no unwrap. The cost is that aliasing through another `let` loses it and the agent must repeat the hatch; a wrapper type would carry it through inference.
5. **Plain arrows mean `local` in signatures.** Every exported function used in parallel code needs an explicit `(sendable ...)` in its `sig`. Exporting inferred modes would be quieter but makes a body edit silently change a module's contract.
6. **Pool as capability.** Explicit `pool` arguments thread through every parallel function; a lazy global pool would be shorter, but violates 03 §8 and hides the domain count.

## 15. Error codes introduced or used by this file

10 §4 lists these codes with the rest of the catalogue.

| Code | Severity | Meaning | Fix shape |
|---|---|---|---|
| `send/unsendable-capture` | error | a closure required sendable captures a local value; `unsafe_sites` lists each capture | return values / atomic / mutex (m) |
| `send/local-arrow` | error | a function value of mode `local` (named function, parameter, or partial application) is passed where `(sendable (-> ...))` is required; the message prints the chain of free variables that made it local | annotate or restructure (h) |
| `send/mode-mismatch` | error | a value whose moded type carries a sendable demand (`(Par.spawn pool)`, a function with a `(sendable (-> ...))` parameter, a primitive whose scheme has `(sendable a)`) flows into a position that cannot carry it (a type variable, an inferred position, a plain arrow, §5.2), or arguments or branches instantiate a type variable with incompatible modes | annotate the parameter `(sendable (-> ..))` or apply the function directly (h) |
| `send/not-sendable-type` | error | a type required sendable (`(sendable a)` constraint, atomic contents, DLS, branch result, promise) is local | change the type; declare `(type t sendable)` if the representation permits (m) |
| `send/lock-escape` | error | `with_lock`/`swap_lock` body result is not sendable | return a sendable projection or copy (m) |
| `send/sig-grade` | error | implementation grade or mode exceeds the one declared in `sig`; names the field, constructor or free variable | fix representation or weaken the declaration (h) |
| `send/forbidden-import` | error | import of `Domain`, `Domainslib`, `Thread`, `Eio.Domain_manager` or `Eio.Executor_pool` | use `Par` (h) |
| `send/missing-audit` | error | `sendable` in a `.nli` without a non-empty `(audit "...")` | add the audit string (h) |
| `send/unsafe-reason` | error | `unsafe_sendable` reason is not a string literal, or is empty or only whitespace | supply one (h) |
| `send/unsafe-denied` | error | `unsafe_sendable` under `--deny-unsafe` | remove the hatch (h) |
| `send/par-in-fiber` | warning | a `Par` operation inside a function passed to an `Eio.Fiber` primitive or to `Eio.Clock.with-timeout?` blocks the scheduler | move it out of the fiber (h) |
| `send/lock-order` | error | a lock call on the run path of a levelled lock section whose declared level is not greater than the section's (§4.2) | give the inner lock a higher level, or take one lock (h) |
| `send/par-in-lock` | error | a `Par` operation (`spawn`, `join`, `map`, `for`, `reduce`, `with_pool`) or a `(parallel …)` form inside a lock body; a task that takes the same mutex deadlocks | start and join tasks outside the lock (h) |
| `send/lock-not-applied` | error | a reference to `Mutex.with_lock` or `Mutex.swap_lock` that is not applied directly to the mutex and the body (an alias or partial application hides the lock section) | apply `Mutex.with_lock m (lambda …)` at the use site (h) |

## Limits in v0

- `(lambda (()) e)` types as `(-> unit T)`. `(lambda () e)` is typed as `T` while the emitter prints `fun () -> e`, a known defect (09 §3.5); write `(lambda (()) e)`.
- `compare_and_set` compares physically at every sendable type (03 §5).
- `Par.map` takes lists only; there is no `iarray` variant.
- There are no `Executor_pool` or `Domain_manager` wrappers (09 §3.18).
- `domain_local` is a built-in constructor (03 §4.1, 02 §3.2) with `Par.Dls.*` in the prelude; Eio fiber-local keys are not exposed.
- `(Par.reduce pool f z xs)` is deterministic for every `f` and, for `xs = x0 :: rest`, equals `List.fold_left f x0 rest` when `f` is associative; `z` only answers `[]`.

### Known limitations of the checker

All but the last are conservative (a rejection or a missing secondary diagnostic) or message-level; none of those admits a program that races.

- A GADT parameter is invariant (03 §4.4), so an instance carrying sendable arrows (`(t (list (sendable (-> int int))))`) does not accept a value built at a local-arrow instance, where the equivalent variant would by variance; such a program is rejected (`send/local-arrow`).
- A GADT is graded once over all its constructors: a value built by a sendable constructor (`(I 3) : (t int)`) is local when a sibling constructor holds a local field (`(R ((r : (ref int))) (t (ref int)))`), even at an instance no local constructor builds.
- A GADT constructor variable that is bare in one index and under a non-reflecting constructor in another (`(t a (mutex a))`) still grades local through the second occurrence, even when the bare position would grade it sendable.
- `(module N (F A))` with `F` not found leaves `N` unsealed and unreported by the send pass (the missing functor is reported by the type checker).
- The well-formedness check of written types does not visit sig vals that mention the sig's own types, nor lambda-parameter or let-pattern annotations; the construction sites still reject, so this is diagnostic incompleteness.
- Cells are strictly invariant in their modes (§5.2); a `ref` of sendable functions does not flow where local ones are described.
- One cause can yield more than one `send/*` diagnostic.
- A `total/*` error stops the send pass for that file; the file is rejected regardless.
- Structural equality (polymorphic `=`/`compare`) on `(atomic T)`, `(Par.promise T)` and `(mutex T)` is not rejected by the send pass: on `(mutex T)` it raises at runtime (the `Mutex.t` custom block), and on `atomic` or `promise` it is an unsynchronised read of an atomic location.
