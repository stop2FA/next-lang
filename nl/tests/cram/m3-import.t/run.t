`(import M (ocaml "f.nli"))` loads a signature file relative to the importing file (11 §6).

  $ nl check --format json --deterministic prog.nl
  {"summary":{"errors":0,"warnings":0,"suppressed":0,"trust":{"assumed":0,"nli_refined":0,"partial":0,"unsafe_sendable":0,"audited":0,"lint_allowed":0,"provenance":0},"contracts":{"fns":1,"contracted":0,"refined_types":0},"truncated":false,"ok":true}}

Ambient items are reported only under `--strict`, at each reference.

  $ nl check --strict --format json --deterministic prog.nl
  {"schema":1,"code":"type/ambient","severity":"warning","message":"`Sys.getenv?` performs ambient IO; pass a capability instead","explanation":"A call to or reference of an (effect ambient) item of an imported .nli performs IO without a capability; reported only under --strict.","span":{"file":"prog.nl","start":65,"end":76,"line":4,"col":4,"end_line":4,"end_col":15,"path":[1,5,0]},"fixes":[{"title":"take an Eio capability as a parameter","applicability":"hint","class":"local","edits":[]}],"related":{"doc":"nl-docs#type/ambient","see":[]},"root_cause_id":"3ed84c"}
  {"summary":{"errors":0,"warnings":1,"suppressed":0,"trust":{"assumed":0,"nli_refined":0,"partial":0,"unsafe_sendable":0,"audited":0,"lint_allowed":0,"provenance":0},"contracts":{"fns":1,"contracted":0,"refined_types":0},"truncated":false,"ok":true}}

A missing file, a malformed signature and a bare import.

  $ nl check --format json --deterministic missing.nl
  {"schema":1,"code":"parse/bad-form","severity":"error","message":"cannot read nope.nli: No such file or directory","explanation":"The form does not match the shape its head requires.","span":{"file":"missing.nl","start":0,"end":32,"line":1,"col":1,"end_line":1,"end_col":33,"path":[0]},"expected":"(import Module (ocaml \"file.nli\"))","fixes":[],"related":{"doc":"nl-docs#parse/bad-form","see":[]},"root_cause_id":"ae313b"}
  {"summary":{"errors":1,"warnings":0,"suppressed":0,"trust":{"assumed":0,"nli_refined":0,"partial":0,"unsafe_sendable":0,"audited":0,"lint_allowed":0,"provenance":0},"contracts":{"fns":0,"contracted":0,"refined_types":0},"truncated":false,"ok":false}}
  [1]
  $ nl check --format json --deterministic badprog.nl
  {"schema":1,"code":"parse/bad-form","severity":"error","message":"malformed `val` item","explanation":"The form does not match the shape its head requires.","span":{"file":"bad.nli","start":0,"end":12,"line":1,"col":1,"end_line":1,"end_col":13,"path":[0]},"expected":"(val name : type attr*)","fixes":[],"related":{"doc":"nl-docs#parse/bad-form","see":[]},"root_cause_id":"ae313b"}
  {"summary":{"errors":1,"warnings":0,"suppressed":0,"trust":{"assumed":0,"nli_refined":0,"partial":0,"unsafe_sendable":0,"audited":0,"lint_allowed":0,"provenance":0},"contracts":{"fns":0,"contracted":0,"refined_types":0},"truncated":false,"ok":false}}
  [1]
  $ nl check --format json --deterministic noocaml.nl
  {"schema":1,"code":"parse/bad-form","severity":"error","message":"import needs (ocaml \"file.nli\")","explanation":"The form does not match the shape its head requires.","span":{"file":"noocaml.nl","start":0,"end":12,"line":1,"col":1,"end_line":1,"end_col":13,"path":[0]},"expected":"(import Module (ocaml \"file.nli\"))","fixes":[],"related":{"doc":"nl-docs#parse/bad-form","see":[]},"root_cause_id":"ae313b"}
  {"summary":{"errors":1,"warnings":0,"suppressed":0,"trust":{"assumed":0,"nli_refined":0,"partial":0,"unsafe_sendable":0,"audited":0,"lint_allowed":0,"provenance":0},"contracts":{"fns":0,"contracted":0,"refined_types":0},"truncated":false,"ok":false}}
  [1]

The shim spells the imported value.

  $ nl emit --format text prog.nl
  let home () : string option = Sys.getenv_opt "HOME"
