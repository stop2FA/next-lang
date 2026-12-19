# 01. Goals

## Intent

A programming language whose primary author and reviewer is an LLM agent working in a compile-feedback loop (an agent writes a file, runs `nl check`, reads JSON diagnostics, edits, repeats). Humans set direction and read summaries; they are not required to read nl source.

The language exists to move correctness from tests into the type checker, so that "it compiles" carries as much meaning as the domain allows, and so that an agent's mistakes are caught by the compiler rather than in production.

## Goals (ranked)

1. **Diagnostics an agent can act on.** Every rejection says what was expected, what was found, where (node path), and what edit would fix it. Deterministic. One error per root cause. See 10-diagnostics.md.
2. **A surface an agent can adopt from one page.** Regular s-expression syntax, no precedence, no indentation sensitivity, every form maps to one OCaml construct with the same name. See 02-surface.md.
3. **Proofs over tests, where decidable.** ADTs, GADTs (limited), abstract types with smart constructors, refinement types checked by SMT and erased at runtime, exhaustive matching, termination checking. See 03, 04, 06.
4. **Data-race freedom by construction.** A `sendable` discipline checked by the front-end; parallel primitives only accept sendable captures. See 07-parallel.md.
5. **Memory safety.** Garbage collection (OCaml 5 runtime). No manual memory management in v0.
6. **Fast compile, fast run.** Emits OCaml 5.2 native code. Refinement checking is budgeted per obligation and cached. Target: `nl check` on a 1k-line module under 2 s warm, under 10 s cold including SMT.
7. **Interop.** Any opam library callable through a declared signature. See 11-emission.md §6.
8. **Determinism.** Fixed evaluation order, no unspecified behaviour, reproducible emission.
9. **Safe, same-syntax macros.** Hygienic pattern macros and built-in derivers. See 08-macros.md.

## Non-goals (v0)

- Human-ergonomic syntax. Readability by humans is not a requirement; readability by an agent reviewing a diff is.
- Full dependent types. GADTs plus refinements cover the v0 proof budget.
- Rust-style ownership or a GC-free runtime. OxCaml modes MAY be adopted later as a backend option.
- Constrained decoding / tokenizer alignment. Agents write files; the compiler is the feedback channel.
- A verified compiler or mechanized metatheory. The kernel is small and tested, not proven. Mechanization MAY come after the core stabilizes.
- Procedural macros, reader macros, type-directed macros.
- Exceptions as a user-level control-flow mechanism.
- Objects, classes, polymorphic variants.
- Raw OCaml 5 effect handlers (`perform`). IO goes through eio capabilities.

(Not a non-goal: labelled and optional arguments exist and are OCaml's, with OCaml 5.2's application rules; 02 §3.1, 03 §4.6.)

## Anti-goals (things that would make this a failure even if it works)

- The agent needs more iterations to get a program green in nl than in plain OCaml. (Measured by the benchmark harness, 05-testing.md.)
- A passing `nl check` that admits a data race, a non-exhaustive match, a division by zero, or an out-of-bounds index without an explicit `unsafe` marker.
- Diagnostics that cascade, that are non-deterministic, or that omit the expected/actual pair.
- Emitted OCaml that a reviewer cannot map back to the nl source.
- Silent degradation: a solver timeout or an unsupported construct that is accepted instead of rejected.

## Constraints

- Toolchain: OCaml 5.2.0, dune, eio 1.3, domainslib 0.5.2, saturn 1.0.0, yojson, sexplib. Z3 4.13 for refinements. qcheck for property tests.
- Platform: Linux x86_64 first.
- The compiler itself is written in OCaml (OCaml is the implementation language; the emitted code is OCaml; one toolchain).
- nl has no training data (the zero-corpus problem). The mitigations are built in: ML semantics the agent already knows, OCaml-named forms, a one-page syntax summary (`nl vocab`, 02-surface.md §7), a compiler loop with actionable diagnostics, and test-validated example programs (05-testing.md §4).

## Design decisions

| Decision | Choice | Why |
|---|---|---|
| New language vs dialect | New front-end emitting OCaml source | GC, native backend, ecosystem and corpus transfer for free; every addition is front-end |
| Surface | S-expressions, 3 bracket kinds | One-page grammar, no precedence, node-addressable diagnostics, trivial macros; compared with OCaml by the benchmark harness (05 §5) |
| Memory | GC | Eliminates a whole class of agent errors |
| Parallelism | Front-end sendable check over OCaml 5 domains | DRF without depending on OxCaml |
| Proofs | ADT/GADT + refinements (SMT) + totality | Decidable, erasable, matches "business logic in types" |
| Errors | `Result`, no exceptions | Typed, total, visible in signatures |
| IO | eio capability passing | Effects visible as parameters; sandboxable |
| Macros | Hygienic pattern macros + built-in derivers | Safe, same-syntax, inspectable |
| Who reads code | LLM agents | Removes human-ergonomics constraints; keeps diff-readability |
