# nl language specification (v0 draft)

`nl` is a placeholder name. Status: v0 draft, under active development.

Read in order. Files 06-11 are detailed sections; 01-05 and 09 define the core and take precedence on conflict.

| File | Content | Status |
|---|---|---|
| 01-goals.md | Intent, goals, non-goals, anti-goals, constraints, decisions already made | core |
| 02-surface.md | Normative surface grammar (s-expressions), one-page syntax summary | core |
| 03-semantics.md | Core forms, types, modules, evaluation order, errors, effects/IO | core |
| 04-totality.md | Exhaustiveness and termination | core |
| 05-testing.md | Tests, properties, contracts; benchmark harness | core |
| 06-refinements.md | Refinement types (SMT-checked, erased) | section |
| 07-parallel.md | Data-race freedom: sendable discipline, parallel primitives | section |
| 08-macros.md | Hygienic pattern macros, derivers | section |
| 09-mvp.md | Milestones, gates, what v0 does not provide | core |
| 10-diagnostics.md | JSON diagnostics schema, error codes, tool protocol | section |
| 11-emission.md | OCaml 5.2 emission, dune layout, interop | section |

Conflict rule: where a section file disagrees with 02/03 on syntax, 02/03 win. Where a section file disagrees with another section file, the earlier-numbered file wins, with one stated exception: 11 is normative for emitted OCaml and the `Nl_rt` runtime, 07 is normative for typing rules.

Normative words: MUST, MUST NOT, SHOULD, MAY (RFC 2119).

Trust model: nl programs are written and reviewed by LLM agents. The compiler is the oracle. Every guarantee in this spec is a guarantee the compiler enforces, not a convention.
