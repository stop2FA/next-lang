# nl

`nl` is an LLM-first programming language: an s-expression surface over ML semantics. Programs are meant to be
written and reviewed by LLM agents, with the compiler as the oracle: every guarantee the specification states is
one the compiler enforces. The compiler (OCaml, under `nl/`) checks a program (types, totality, refinements
proved with z3, data-race freedom, lints) and emits OCaml 5.2 with Eio, built by dune, or JavaScript through
Melange.

Status: v0 draft, under active development. This is not a release; the language, the tools and the runtime
change without notice. `nl` is a placeholder name.

The specification is `spec/` (start at `spec/README.md`); the tool commands are specified in
`spec/10-diagnostics.md` §3.

## Prerequisites

- OCaml 5.2 and dune 3.8 or later, with the libraries listed in `nl/nl.opam`, `nl/nl_rt.opam` and
  `nl/nl-sql.opam`.
- `z3` on `PATH` for refinement proofs and SQL policy checks.
- For the Melange target: Melange and Node.js.

## Building

```
cd nl && dune build @install
```

The compiler is `nl/_build/default/bin/main.exe` (called `nl` below). Note that `/usr/bin/nl` on most systems is a
different tool (the line-numbering filter).

## Commands

`nl fmt`, `vocab`, `check`, `expand`, `emit`, `build`, `type`, `sig`, `examples`, `test`, `audit`, `scope`,
`serve`, `sql-gen` and `bench-agent` (the benchmark harness, which runs the task set of the bench tree named by
`--out`). `nl COMMAND --help` describes each one.

## Building and running a native program

A program whose entry is `(fn main ((env : Eio.env)) : unit ...)` becomes an executable with one command:

```
nl build --native main.nl --out build/
```

It checks and emits `main.nl`, writes a dune project into `build/`, runs `dune build`, and prints the path of the
executable (`build/_build/default/bin/main.exe`). A check error stops it with `nl check`'s diagnostics; a dune
failure is reported with dune's text; both exit 1.

The emitted project links the runtime library `nl_rt`, which findlib finds through `OCAMLPATH` and then in the
switch's lib. The compiler refuses to build (`build/runtime-mismatch`) when that `nl_rt` is not the runtime it was
built with. To build against a checkout's own runtime, put its install tree first on `OCAMLPATH`:

```
OCAMLPATH=<checkout>/nl/_build/install/default/lib nl build --native main.nl --out build/
```

`nl emit --out DIR` writes the same project without building it; `nl test main.nl` runs the program's tests.

## Finding what the prelude has

- `nl vocab --core` prints the one-page summary of the language; `nl vocab --json` lists every prelude binding,
  macro and deriver.
- `nl sig List`, `nl sig Eio`, `nl sig Eio.Path` list a prelude module's items with their types and their
  `(example ..)` rows (`--format text` for one line per item). A dotted path names a submodule.
- `nl examples --topic T --root <checkout>` lists the example programs tagged with a topic (`lists`, `io`, `sql`,
  ...), with their sources. `examples/README.md` describes them.
- `nl check` names the nearest items when a name under a prelude module does not exist, for example
  `(Eio.Path.read-dirs p)` gets the fixes `use Eio.Path.read-dir` and
  `nearest in Eio.Path: read-dir, mkdirs, open-dir?, read-range, load-max; list them all with: nl sig Eio.Path`.

## Tests

- Unit: from `nl/`, `dune build @install tests/unit/all.exe`, then in
  `nl/_build/default/tests/unit` run `OCAMLPATH=<checkout>/nl/_build/install/default/lib ./all.exe`.
- Cram: from `nl/`, `dune test tests/cram`.
- End to end: `bash nl/tests/e2e/run.sh` (it builds each case outside the workspace against the checkout's own
  runtime).

## Known limitations

- Macro hygiene in emitted code. `nl check` resolves a name written in a macro template where the macro is
  defined (spec 08 §2.3). The emitter prints the name as text, and OCaml then resolves it where the macro is
  used. If the use site has its own binding of that name (a parameter, a `let`, a module item, an `(open ..)`,
  a constructor or a record field of the same name), the emitted program can use that binding instead.
  `nl check` reports no error for such a program, and what it proved is about the program it resolved, not
  about the emitted one. Example: a top-level `(val one : int 5)`, a macro whose template is `(+ y one)`, and
  a use of the macro inside a function that has a parameter named `one`. Until this is fixed in the emitter,
  do not use a macro where a name its template writes is also bound at the use site.
- A refined type declared in a functor body is not enforced on values built through an application of that
  functor. A violation shows only at run time.
- The payload of a variant constructor of an imported `.nli` type is not checked against a refined alias
  in its declaration.
- GPU compute is not built yet, and the spec does not describe it yet. First-class GPU support is a goal of
  the alpha release, in two forms: code that offloads a computation to the GPU explicitly, and a compiler that
  recognises a computation that fits and offloads it. Today parallel code runs on CPU domains (spec 07).

## Licence

The compiler, checker and tools (`nl/bin`, `nl/lib`, `nl/gen`, `nl/sql-tool` and the tests) are under
GPL-3.0-or-later. Everything that ends up inside a compiled program (the runtime `nl/rt`, the prelude
`nl/prelude`, `examples/`, and the five compiler files whose text is copied into emitted code or into the runtime:
`nl/lib/emit/rt_inline.ml`, `nl/lib/emit/rt_inline_eio.ml`, `nl/lib/emit/dune_gen.ml`, `nl/lib/sql/sql_text.ml` and
`nl/lib/https/https_origin.ml`, each marked `SPDX-License-Identifier: MIT`) and the specification `spec/` are
under the MIT licence. `nl/rt/sql/nl_rt_sql_io.ml` also holds portions adapted from pgx, which stay under the pgx
licence (GNU LGPL with the OCaml linking exception). `LICENSE` has the full map; the licence texts are in
`LICENSES/`. This README and the `LICENSE` map itself are under the MIT licence.

Output of the compiler, including any code it emits or expands into a program, is not covered by the GPL and may be
used under the MIT licence.
