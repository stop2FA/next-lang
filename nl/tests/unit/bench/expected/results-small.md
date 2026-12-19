# nl bench-agent — results, 2026-01-01

## Procedure

- Compiler commit: -
- Driver: null
- Models: m
- Languages: nl, ocaml
- Iteration cap: 8
- Tasks: 2 (set digest SD)
- nl page: `nl vocab --core`, SHA-256 NP
- OCaml page: `pages/ocaml.md` of the run, SHA-256 OP
- Command: `nl bench-agent --driver null`

## Bar (05 §5)

| Model | nl median | OCaml median | Tasks counted | Met |
| --- | --- | --- | --- | --- |
| m | 5 | 1.5 | 2 | no |
| overall | 5 | 1.5 | 2 | no |

- bar m: nl 5 ocaml 1.5 → NOT met (2 tasks)
- bar overall: nl 5 ocaml 1.5 → NOT met (2 tasks)

## By model and language

| Model | Lang | Median iterations (all tasks) | Green ≤ cap | Hidden pass | Mean tokens | Total tokens | Cache read | Billed-equiv tokens | Warnings | Contracts |
| --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- |
| m | nl | 5 | 1/2 | 1/2 | 200 | 400 | 0 | 400 | 0 | 0/0 |
| m | ocaml | 1.5 | 2/2 | 2/2 | 200 | 200 | 0 | 200 | - | - |

## By tag

| Tag | Model | nl median | OCaml median | nl hidden | OCaml hidden |
| --- | --- | --- | --- | --- | --- |
| plain | m | 1 | 2 | 1/1 | 1/1 |
| errors | m | 9 | 1 | 0/1 | 1/1 |

## Per task

### m

| Task | Tags | nl iter | OCaml iter | nl hidden | OCaml hidden | nl tokens | OCaml tokens |
| --- | --- | --- | --- | --- | --- | --- | --- |
| T01 | plain | 1 | 2 | pass | pass | 100 | 200 |
| T02 | errors | >8 | 1 | fail | pass | 300 | - |

## nl diagnostics hit

| Code | Count | Cells |
| --- | --- | --- |
| type/mismatch | 2 | 1 |
| syntax/parse | 1 | 1 |

## Failures

### No code block

- m nl: 1
- m ocaml: 0

### Driver errors

none

### Compiler faults

- T02 m nl: 1 iteration(s) exited 3 or 4

## Limits

- One run: there is no variance estimate.
- The models are not deterministic; a second run can give other numbers.
- The one-page pages are the only documentation the models see.
- A median counts a cell that was not green within the cap as one worse than the cap (9).
- Cells with a driver error are excluded from medians and bars, together with their paired cell.
- The bar is a median over the bar tasks (no refinements, parallel or invariants tag): the per-task iterations, green counts and tokens in the tables above can differ between the languages while the bar is met.
- Tasks tagged parallel are not checked for actual parallelism: a sequential solution passes their hidden tests.
- A task asking for a closed error type accepts an nl closed error row where OCaml must use a nominal variant.
- A cell reloaded from a `--deterministic` run contributes no `cost_usd`, so the cost total can under-count after a resume.
- Hidden tests compare behaviour only: structure a task text asks for (e.g. "a single match with a guard") is not checked.
- Billed-equiv tokens count a cache read at 0.1× an input token for every provider, whatever the provider charges; Mean and Total tokens are raw.
- This report does not analyse page gaps; the cells' `iter-N.txt` files show them.

## Artefacts

Per-cell records are under `tree/2026-01-01/<model>-<lang>/T<nn>/`: `iter-N.reply`, `iter-N.nl|ml`, `iter-N.txt`, `iter-N.prompt` (the system and user prompt sent), `iter-N.error` (driver failures only), `hidden.txt` and `run.json`.
