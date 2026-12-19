  $ nl check --format text extra.nl
  extra.nl:1:4 error parse/unbalanced-paren: unexpected closing `)` with no open bracket
    fix: delete the extra `)`
  1 errors, 0 warnings
  [1]
  $ nl check --format json --deterministic --max-diagnostics 1 multi.nl
  {"schema":1,"code":"parse/unbalanced-paren","severity":"error","message":"unexpected closing `)` with no open bracket","explanation":"Brackets must nest and match so that every form has one unambiguous extent and path.","span":{"file":"multi.nl","start":3,"end":4,"line":1,"col":4,"end_line":1,"end_col":5,"path":[1]},"actual":")","fixes":[{"title":"delete the extra `)`","applicability":"hint","class":"local","edits":[]}],"related":{"doc":"nl-docs#parse/unbalanced-paren","see":[]},"root_cause_id":"7a82c4"}
  {"summary":{"errors":2,"warnings":0,"suppressed":1,"trust":{"assumed":0,"nli_refined":0,"partial":0,"unsafe_sendable":0,"audited":0,"lint_allowed":0,"provenance":0},"contracts":{"fns":0,"contracted":0,"refined_types":0},"truncated":true,"ok":false}}
  [1]
  $ nl check --format text --max-diagnostics 1 multi.nl
  multi.nl:1:4 error parse/unbalanced-paren: unexpected closing `)` with no open bracket
    fix: delete the extra `)`
  2 errors, 0 warnings (1 suppressed)
  [1]
  $ nl check --deny-warnings --deterministic ok.nl
  {"summary":{"errors":0,"warnings":0,"suppressed":0,"trust":{"assumed":0,"nli_refined":0,"partial":0,"unsafe_sendable":0,"audited":0,"lint_allowed":0,"provenance":0},"contracts":{"fns":0,"contracted":0,"refined_types":0},"truncated":false,"ok":true}}
  $ nl check --fmt-check --deterministic messy.nl
  {"schema":1,"code":"parse/not-canonical","severity":"error","message":"file is not in canonical form","explanation":"Canonical layout makes diffs and agent edits predictable; the formatter output is the single accepted form.","span":{"file":"messy.nl","start":0,"end":41,"line":1,"col":1,"end_line":3,"end_col":1,"path":[0]},"fixes":[{"title":"run nl fmt","applicability":"hint","class":"local","edits":[]}],"related":{"doc":"nl-docs#parse/not-canonical","see":[]},"root_cause_id":"ed1750"}
  {"summary":{"errors":1,"warnings":0,"suppressed":0,"trust":{"assumed":0,"nli_refined":0,"partial":0,"unsafe_sendable":0,"audited":0,"lint_allowed":0,"provenance":0},"contracts":{"fns":1,"contracted":0,"refined_types":0},"truncated":false,"ok":false}}
  [1]
  $ nl check nope.nl 2>&1
  nl: nope.nl: no such file
  [2]
  $ nl check 2>/dev/null
  [2]
  $ nl check . 2>&1
  nl: .: Is a directory
  [2]
  $ nl fmt --deterministic extra.nl
  {"schema":1,"code":"parse/unbalanced-paren","severity":"error","message":"unexpected closing `)` with no open bracket","explanation":"Brackets must nest and match so that every form has one unambiguous extent and path.","span":{"file":"extra.nl","start":3,"end":4,"line":1,"col":4,"end_line":1,"end_col":5,"path":[1]},"actual":")","fixes":[{"title":"delete the extra `)`","applicability":"hint","class":"local","edits":[]}],"related":{"doc":"nl-docs#parse/unbalanced-paren","see":[]},"root_cause_id":"7a82c4"}
  {"summary":{"errors":1,"warnings":0,"suppressed":0,"trust":{"assumed":0,"nli_refined":0,"partial":0,"unsafe_sendable":0,"audited":0,"lint_allowed":0,"provenance":0},"contracts":{"fns":0,"contracted":0,"refined_types":0},"truncated":false,"ok":false}}
  [1]
  $ nl --help=plain | grep -A2 'sql-gen'
         sql-gen [OPTION]…
             Generate one typed query module (.nli and .ml) per query of a
             describe document.
