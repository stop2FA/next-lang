nl bench-agent: the benchmark harness, exercised with the null driver so no network and no claude
are needed. The null driver is green at iteration 1; its hidden tests then run and fail.

  $ export XDG_CACHE_HOME=$PWD/xdg

A deterministic JSON run over the two-task fixture tree: cells, bars, summary.

  $ nl bench-agent --driver null --out tree --date 2026-01-01 --deterministic --format json --models m-small
  {"task":"T01","model":"m-small","lang":"nl","iterations_to_green":1,"tokens":null,"hidden_tests_pass":false}
  {"task":"T01","model":"m-small","lang":"ocaml","iterations_to_green":1,"tokens":null,"hidden_tests_pass":false}
  {"task":"T14","model":"m-small","lang":"nl","iterations_to_green":1,"tokens":null,"hidden_tests_pass":false}
  {"task":"T14","model":"m-small","lang":"ocaml","iterations_to_green":1,"tokens":null,"hidden_tests_pass":false}
  {"bar":{"model":"m-small","nl_median":1,"ocaml_median":1,"met":true,"tasks":2}}
  {"bar":{"model":null,"nl_median":1,"ocaml_median":1,"met":true,"tasks":2}}
  {"summary":{"cells":4,"errors":0,"results":"tree/RESULTS-2026-01-01.md","ok":true}}

The results document is byte-stable under --deterministic.

  $ cat tree/RESULTS-2026-01-01.md
  # nl bench-agent — results, 2026-01-01
  
  ## Procedure
  
  - Compiler commit: -
  - Driver: null
  - Models: m-small
  - Languages: nl, ocaml
  - Iteration cap: 8
  - Tasks: 2 (set digest 37a18c1c37c0ba00b470a978322ce64a07a42c20f3bb4b01cf047050ae92110d)
  - nl page: `nl vocab --core`, SHA-256 33a3a6f12cba0ee213b4d61a37fbefc3d42b36224a574f6f6c4cf75f6890d09c
  - OCaml page: `pages/ocaml.md` of the run, SHA-256 d89e1cd110dfc85c6d89a0fb1335f669ded1d70c8e1d3b52e0d3b43488e74207
  - Command: `nl bench-agent --driver null --out tree --date 2026-01-01 --deterministic --format json --models m-small`
  
  ## Bar (05 §5)
  
  | Model | nl median | OCaml median | Tasks counted | Met |
  | --- | --- | --- | --- | --- |
  | m-small | 1 | 1 | 2 | yes |
  | overall | 1 | 1 | 2 | yes |
  
  - bar m-small: nl 1 ocaml 1 → met (2 tasks)
  - bar overall: nl 1 ocaml 1 → met (2 tasks)
  
  ## By model and language
  
  | Model | Lang | Median iterations (all tasks) | Green ≤ cap | Hidden pass | Mean tokens | Total tokens | Cache read | Billed-equiv tokens | Warnings | Contracts |
  | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- |
  | m-small | nl | 1 | 2/2 | 0/2 | - | - | - | - | 0 | 0/0 |
  | m-small | ocaml | 1 | 2/2 | 0/2 | - | - | - | - | - | - |
  
  ## By tag
  
  | Tag | Model | nl median | OCaml median | nl hidden | OCaml hidden |
  | --- | --- | --- | --- | --- | --- |
  | plain | m-small | 1 | 1 | 0/1 | 0/1 |
  | errors | m-small | 1 | 1 | 0/1 | 0/1 |
  
  ## Per task
  
  ### m-small
  
  | Task | Tags | nl iter | OCaml iter | nl hidden | OCaml hidden | nl tokens | OCaml tokens |
  | --- | --- | --- | --- | --- | --- | --- | --- |
  | T01 | plain | 1 | 1 | fail | fail | - | - |
  | T14 | errors | 1 | 1 | fail | fail | - | - |
  
  ## nl diagnostics hit
  
  | Code | Count | Cells |
  | --- | --- | --- |
  
  ## Failures
  
  ### No code block
  
  - m-small nl: 0
  - m-small ocaml: 0
  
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
  
  ## Artefacts
  
  Per-cell records are under `tree/2026-01-01/<model>-<lang>/T<nn>/`: `iter-N.reply`, `iter-N.nl|ml`, `iter-N.txt`, `iter-N.prompt` (the system and user prompt sent), `iter-N.error` (driver failures only), `hidden.txt` and `run.json`.

The same run in text mode (a second date, so nothing is reloaded).

  $ nl bench-agent --driver null --out tree --date 2026-01-02 --deterministic --format text --models m-small
  T01  m-small  nl     green@1  tokens -  hidden fail
  T01  m-small  ocaml  green@1  tokens -  hidden fail
  T14  m-small  nl     green@1  tokens -  hidden fail
  T14  m-small  ocaml  green@1  tokens -  hidden fail
  bar m-small: nl 1 ocaml 1 → met (2 tasks)
  bar overall: nl 1 ocaml 1 → met (2 tasks)
  results: tree/RESULTS-2026-01-02.md

Usage errors: exit 2, one stderr line each.

  $ nl bench-agent --driver null --out tree --iterations 9
  nl: --iterations: 9 is not in 1..8
  [2]
  $ nl bench-agent --driver null --out tree --iterations 0
  nl: --iterations: 0 is not in 1..8
  [2]
  $ nl bench-agent --driver replay --out tree
  nl: --driver replay needs --replay DIR
  [2]
  $ nl bench-agent --driver null --replay x --out tree
  nl: --replay DIR needs --driver replay
  [2]
  $ nl bench-agent --driver replay --record x --replay y --out tree
  nl: --record cannot be used with --driver replay
  [2]
  $ nl bench-agent --driver null --out tree --tasks T99
  nl: --tasks: unknown task T99
  [2]
  $ nl bench-agent --driver null --out tree --langs cobol
  nl: option '--langs': invalid element in list ('cobol'): invalid value
      'cobol', expected either 'nl' or 'ocaml'
  Usage: nl bench-agent [OPTION]…
  Try 'nl bench-agent --help' or 'nl --help' for more information.
  [2]
  $ nl bench-agent --driver null --out tree --date 26-01-01
  nl: --date: 26-01-01 is not YYYY-MM-DD
  [2]
  $ nl bench-agent --driver null --out tree --models a,a
  nl: --models: duplicate model a
  [2]
  $ nl bench-agent --driver null --out tree --models 'A B'
  nl: --models: A B is not a model name ([a-z0-9.-]+)
  [2]
  $ nl bench-agent --probe --driver null --out tree
  nl: --probe needs --driver claude
  [2]
  $ nl bench-agent --driver null --out missing
  nl: missing/tasks: cannot read
  [2]

The flag list.

  $ nl bench-agent --help=plain | head -20
  NAME
         nl-bench-agent - Run the agent benchmark: each task, model and
         language through the check-and-retry loop.
  
  SYNOPSIS
         nl bench-agent [OPTION]…
  
  OPTIONS
         --call-timeout=N (absent=300)
             Seconds each model call may take before it is killed (default
             300); a positive integer.
  
         --date=YYYY-MM-DD
             Run date (default today, local time).
  
         --deterministic
             Drop timing, cost and the compiler commit.
  
         --driver=D (absent=claude)
             Model driver: claude, replay, null or ref.
