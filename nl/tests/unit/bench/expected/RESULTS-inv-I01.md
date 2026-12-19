# nl bench-agent — results, 2026-01-01

## Procedure

- Compiler commit: -
- Driver: ref
- Models: m-small
- Languages: nl
- Iteration cap: 8
- Tasks: 1 (set digest 33c27728995ee5c4b4d1fc47aedc1b26d9140de535201265b9b2e3ec33000444)
- nl page: `nl vocab --core`, SHA-256 33a3a6f12cba0ee213b4d61a37fbefc3d42b36224a574f6f6c4cf75f6890d09c
- OCaml page: `pages/ocaml.md` of the run, SHA-256 d89e1cd110dfc85c6d89a0fb1335f669ded1d70c8e1d3b52e0d3b43488e74207
- Command: `nl bench-agent --out tree --date 2026-01-01 --deterministic --format json --models m-small --driver ref --tasks I01 --langs nl`

No plain tasks in this run.

## Invariants track

| Model | Lang | Median iterations (all tasks) | Green ≤ cap | Hidden pass | Mean tokens | Total tokens | Cache read | Billed-equiv tokens | Warnings | Contracts |
| --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- |
| m-small | nl | 1 | 1/1 | 1/1 | - | - | - | - | 0 | 1/1 |

## By tag

| Tag | Model | nl median | OCaml median | nl hidden | OCaml hidden |
| --- | --- | --- | --- | --- | --- |
| invariants | m-small | 1 | - | 1/1 | 0/0 |

## Per task

### m-small

| Task | Tags | nl iter | OCaml iter | nl hidden | OCaml hidden | nl tokens | OCaml tokens |
| --- | --- | --- | --- | --- | --- | --- | --- |
| I01 | invariants | 1 | — | pass | — | - | — |

## nl diagnostics hit

| Code | Count | Cells |
| --- | --- | --- |

## Failures

### No code block

- m-small nl: 0

### Driver errors

none

### Compiler faults

none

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
- The 05 §5 bar is not applied to the invariants track.
- A hidden proof client can rely on a solution's `ensures`, result refinements and sig invariants, not on its `requires`; a prescribed `requires` shows only in the Contracts column.

## Artefacts

Per-cell records are under `tree/2026-01-01/<model>-<lang>/I<nn>/`: `iter-N.reply`, `iter-N.nl|ml`, `iter-N.txt`, `iter-N.prompt` (the system and user prompt sent), `iter-N.error` (driver failures only), `hidden.txt` and `run.json`.
