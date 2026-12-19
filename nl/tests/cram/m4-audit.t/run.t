`nl audit --partial` lists every `(partial "reason")` function and each called interop `(partial)`
item with its transitive callers (04 §2 rule 3). A file that does not check prints its diagnostics.

  $ nl audit --partial --deterministic --format json audit.nl
  {"audit":"partial","fn":"M.loop","span":{"file":"audit.nl","start":12,"end":72,"line":2,"col":3,"end_line":2,"end_col":63,"path":[0,2]},"reason":"server loop","transitive_callers":["M.serve","main"]}
  {"audit":"partial","fn":"spin","span":{"file":"audit.nl","start":115,"end":174,"line":5,"col":1,"end_line":5,"end_col":60,"path":[1]},"reason":"event loop","transitive_callers":[]}
  {"audit":"partial","fn":"Eio.Net.accept","span":{"file":"audit.nl","start":350,"end":364,"line":11,"col":17,"end_line":11,"end_col":31,"path":[2,5,1,2,2,1,0]},"reason":"interop signature","transitive_callers":["main","wait"]}
  $ nl audit --partial --format text audit.nl
  M.loop (2:3) "server loop" <- M.serve, main
  spin (5:1) "event loop" <- (none)
  Eio.Net.accept (11:17) interop <- main, wait
  $ nl audit --partial --deterministic --format json bad.nl
  {"schema":1,"code":"type/mismatch","severity":"error","message":"expected int, found string","explanation":"A branch must have the type the context requires; the found type is not it.","span":{"file":"bad.nl","start":29,"end":32,"line":1,"col":30,"end_line":1,"end_col":33,"path":[0,5,2]},"expected":"int","actual":"string","env":[{"name":"n","type":"int"}],"fixes":[{"title":"annotate or change the expression to int","applicability":"hint","class":"local","edits":[]}],"related":{"doc":"nl-docs#type/mismatch","see":["type/ambiguous"]},"root_cause_id":"05baaf"}
  {"summary":{"errors":1,"warnings":0,"suppressed":0,"trust":{"assumed":0,"nli_refined":0,"partial":0,"unsafe_sendable":0,"audited":0,"lint_allowed":0,"provenance":0},"contracts":{"fns":0,"contracted":0,"refined_types":0},"truncated":false,"ok":false}}
  [1]
  $ nl audit --partial --format text bad.nl
  bad.nl:1:30 error type/mismatch: expected int, found string
    fix: annotate or change the expression to int
  1 errors, 0 warnings
  [1]

`--parallel` (07 §9) lists nothing for a file with no unsafe_sendable site and no imported .nli;
exactly one audit must be chosen.

  $ nl audit --parallel audit.nl
  $ nl audit audit.nl
  nl audit: choose one audit: --partial, --refine, --parallel, --provenance, --catch or --sql
  [2]
