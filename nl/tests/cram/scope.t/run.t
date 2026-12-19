nl scope: the review surface of a set of files as one deterministic snapshot; with
--base, the delta against a saved one. base.json is the snapshot of a.nl without the delete-order write
val and the purge fn (and its second Sql.connect).

The snapshot, JSON (one line) and text:

  $ nl scope --format json a.nl b.nl
  {"scope":1,"files":["a.nl","b.nl"],"target":"ocaml","untyped":[],"imports":{"modules":[],"items":0,"shims":[],"targets":[],"audited":[],"paid":[],"catch":[],"countable":[],"target_bound":{"ocaml":[],"melange":[]}},"sql":{"pg":{"read":0,"write":1,"read_vals":[],"write_vals":["a.nl:delete-order"],"exec":0,"exec_count":1,"fetch":0,"transaction":0,"generated":[]},"mssql":{"read":0,"write":0,"batch":0,"read_vals":[],"write_vals":[],"exec":0,"exec_count":0,"fetch":0,"transaction":0,"generated":[]},"queries":{"a.nl:delete-order":{"dialect":["pg"],"policy":[],"reads":[],"writes":[],"check":["no-policy"]}},"routes":{},"unrouted":["a.nl:delete-order"]},"connections":{"Sql.connect":2},"network":{"Eio.Net.listen":0,"Eio.Net.accept":0,"Eio.Net.connect":0,"Ui.fetch":0,"Ui.load":0,"Web.serve":0,"Web.serve-flow":0,"Web.serve-stdio":0,"https_clients":0,"https_sends":0,"https_test_clients":0,"https_with_quota":0,"shim_net_heuristic":[]},"routes":{"names":[],"methods":{"Get":0,"Head":0,"Post":0,"Put":0,"Patch":0,"Delete":0}},"secrets":{"Secret.of-string":0,"Secret.of-env?":0,"Secret.reveal":0},"state":{"vals":[],"makers":{"Bounded.Cache.make":0,"Bounded.Queue.make":0,"Eio.Flight.make":0,"Eio.Disk.make":0,"Eio.Semaphore.make":0,"Mutex.new":0,"Atomic.make":0,"Lazy.cell":0,"Hashtbl.create":0,"Stream.make":0,"Quota.make":0},"locks":0,"flights":0},"typestate":{"once":[],"tracked":[],"transitions":[]},"allows":{"names":{},"reasons":[],"total":0},"trust":{"assumed":0,"nli_refined":0,"partial":0,"unsafe_sendable":0,"audited":0,"lint_allowed":0,"provenance":0,"partial_fns":[],"provenance_items":{},"provenance_nli":[],"sql_items":[]},"tests":{"test":1,"test_io":0,"property":0,"example":0,"fns":3,"contracted":0,"refined_types":0}}

  $ nl scope --format text b.nl a.nl
  files: a.nl, b.nl
  target: ocaml
  sql.pg.write: 1
  sql.pg.write_vals a.nl:delete-order
  sql.pg.exec_count: 1
  sql.queries.a.nl:delete-order.dialect pg
  sql.queries.a.nl:delete-order.check no-policy
  sql.unrouted a.nl:delete-order
  connections.Sql.connect: 2
  tests.test: 1
  tests.fns: 3

The delta against the committed base: an added write val, a connection count 1 -> 2.

  $ nl scope --base base.json --format json a.nl b.nl
  {"scope_delta":1,"base_files":["a.nl","b.nl"],"files":["a.nl","b.nl"],"untyped":{"base":[],"now":[]},"sql":{"pg":{"write":{"before":0,"after":1},"write_vals":{"added":["a.nl:delete-order"],"removed":[]},"exec_count":{"before":0,"after":1}},"queries":{"a.nl:delete-order":{"dialect":{"added":["pg"],"removed":[]},"check":{"added":["no-policy"],"removed":[]}}},"unrouted":{"added":["a.nl:delete-order"],"removed":[]}},"connections":{"Sql.connect":{"before":1,"after":2}},"tests":{"fns":{"before":2,"after":3}}}

  $ nl scope --base base.json --format text a.nl b.nl
  base_files: a.nl, b.nl
  files: a.nl, b.nl
    sql.pg.write 0 -> 1
  + sql.pg.write_vals a.nl:delete-order
    sql.pg.exec_count 0 -> 1
  + sql.queries.a.nl:delete-order.dialect pg
  + sql.queries.a.nl:delete-order.check no-policy
  + sql.unrouted a.nl:delete-order
    connections.Sql.connect 1 -> 2
    tests.fns 2 -> 3

The reverse direction: a base from the current files, a reduced file set: a.nl's names removed, its counts before.

  $ nl scope --format json a.nl b.nl > now.json
  $ nl scope --base now.json --format text b.nl
  base_files: a.nl, b.nl
  files: b.nl
    sql.pg.write 1 -> 0
  - sql.pg.write_vals a.nl:delete-order
    sql.pg.exec_count 1 -> 0
  - sql.queries.a.nl:delete-order.dialect pg
  - sql.queries.a.nl:delete-order.check no-policy
  - sql.unrouted a.nl:delete-order
    connections.Sql.connect 2 -> 0
    tests.fns 3 -> 1

  $ nl scope --base now.json --format json b.nl
  {"scope_delta":1,"base_files":["a.nl","b.nl"],"files":["b.nl"],"untyped":{"base":[],"now":[]},"sql":{"pg":{"write":{"before":1,"after":0},"write_vals":{"added":[],"removed":["a.nl:delete-order"]},"exec_count":{"before":1,"after":0}},"queries":{"a.nl:delete-order":{"dialect":{"added":[],"removed":["pg"]},"check":{"added":[],"removed":["no-policy"]}}},"unrouted":{"added":[],"removed":["a.nl:delete-order"]}},"connections":{"Sql.connect":{"before":2,"after":0}},"tests":{"fns":{"before":3,"after":1}}}

An untyped file: the error diagnostics as nl check prints them, the line (untyped non-empty), the summary; exit 1.
--deterministic drops elapsed_ms from the summary.

  $ cat > bad.nl <<'NL'
  > (fn oops ((n : int)) : string n)
  > NL
  $ nl scope --format json --deterministic b.nl bad.nl
  {"schema":1,"code":"type/mismatch","severity":"error","message":"expected string, found int","explanation":"A branch must have the type the context requires; the found type is not it.","span":{"file":"bad.nl","start":30,"end":31,"line":1,"col":31,"end_line":1,"end_col":32,"path":[0,5]},"secondary":[{"span":{"file":"bad.nl","start":23,"end":29,"line":1,"col":24,"end_line":1,"end_col":30,"path":[0,4]},"label":"return type string declared here"}],"expected":"string","actual":"int","env":[{"name":"n","type":"int"}],"fixes":[{"title":"annotate or change the expression to string","applicability":"hint","class":"local","edits":[]}],"related":{"doc":"nl-docs#type/mismatch","see":["type/ambiguous"]},"root_cause_id":"5d5a19"}
  {"scope":1,"files":["b.nl","bad.nl"],"target":"ocaml","untyped":["bad.nl"],"imports":{"modules":[],"items":0,"shims":[],"targets":[],"audited":[],"paid":[],"catch":[],"countable":[],"target_bound":{"ocaml":[],"melange":[]}},"sql":{"pg":{"read":0,"write":0,"read_vals":[],"write_vals":[],"exec":0,"exec_count":0,"fetch":0,"transaction":0,"generated":[]},"mssql":{"read":0,"write":0,"batch":0,"read_vals":[],"write_vals":[],"exec":0,"exec_count":0,"fetch":0,"transaction":0,"generated":[]},"queries":{},"routes":{},"unrouted":[]},"connections":{},"network":{"Eio.Net.listen":0,"Eio.Net.accept":0,"Eio.Net.connect":0,"Ui.fetch":0,"Ui.load":0,"Web.serve":0,"Web.serve-flow":0,"Web.serve-stdio":0,"https_clients":0,"https_sends":0,"https_test_clients":0,"https_with_quota":0,"shim_net_heuristic":[]},"routes":{"names":[],"methods":{"Get":0,"Head":0,"Post":0,"Put":0,"Patch":0,"Delete":0}},"secrets":{"Secret.of-string":0,"Secret.of-env?":0,"Secret.reveal":0},"state":{"vals":[],"makers":{"Bounded.Cache.make":0,"Bounded.Queue.make":0,"Eio.Flight.make":0,"Eio.Disk.make":0,"Eio.Semaphore.make":0,"Mutex.new":0,"Atomic.make":0,"Lazy.cell":0,"Hashtbl.create":0,"Stream.make":0,"Quota.make":0},"locks":0,"flights":0},"typestate":{"once":[],"tracked":[],"transitions":[]},"allows":{"names":{},"reasons":[],"total":0},"trust":{"assumed":0,"nli_refined":0,"partial":0,"unsafe_sendable":0,"audited":0,"lint_allowed":0,"provenance":0,"partial_fns":[],"provenance_items":{},"provenance_nli":[],"sql_items":[]},"tests":{"test":1,"test_io":0,"property":0,"example":0,"fns":1,"contracted":0,"refined_types":0}}
  {"summary":{"errors":1,"warnings":0,"suppressed":0,"trust":{"assumed":0,"nli_refined":0,"partial":0,"unsafe_sendable":0,"audited":0,"lint_allowed":0,"provenance":0},"contracts":{"fns":1,"contracted":0,"refined_types":0},"truncated":false,"ok":false}}
  [1]

  $ nl scope --format text --base base.json a.nl b.nl bad.nl
  bad.nl:1:31 error type/mismatch: expected string, found int
    fix: annotate or change the expression to string
  untyped: bad.nl
  base_files: a.nl, b.nl
  files: a.nl, b.nl, bad.nl
    sql.pg.write 0 -> 1
  + sql.pg.write_vals a.nl:delete-order
    sql.pg.exec_count 0 -> 1
  + sql.queries.a.nl:delete-order.dialect pg
  + sql.queries.a.nl:delete-order.check no-policy
  + sql.unrouted a.nl:delete-order
    connections.Sql.connect 1 -> 2
    tests.fns 2 -> 3
  1 errors, 0 warnings
  [1]

Each FILE is analysed under its normalised path, so the diagnostics spell it as the snapshot does and the order of two
spellings of one FILE never reaches the output.

  $ nl scope --format text ./bad.nl bad.nl
  bad.nl:1:31 error type/mismatch: expected string, found int
    fix: annotate or change the expression to string
  untyped: bad.nl
  files: bad.nl
  target: ocaml
  1 errors, 0 warnings
  [1]

  $ nl scope --format text bad.nl ./bad.nl > fwd.txt; nl scope --format text ./bad.nl bad.nl > back.txt; cmp fwd.txt back.txt && echo same
  same

Usage errors, exit 2: a base that is not a snapshot, not JSON, missing, or taken for the other target; a missing FILE.

  $ printf '{"scope":1,"files":[],"target":"ocaml","untyped":[],"sql":{"pg":5}}\n' > shape.json
  $ nl scope --base shape.json a.nl
  nl: shape.json: not an nl scope snapshot (scope 1)
  [2]

  $ nl scope --base b.nl a.nl
  nl: b.nl: not an nl scope snapshot (scope 1)
  [2]

  $ nl scope --base nope.json a.nl
  nl: nope.json: No such file or directory
  [2]

  $ nl scope --target melange --base base.json b.nl
  nl: --base base.json was taken for target ocaml
  [2]

  $ nl scope nope.nl
  nl: nope.nl: no such file
  [2]

A directory as FILE or as --base: an IO error, exit 2.

  $ mkdir d
  $ nl scope d
  nl: d: Is a directory
  [2]

  $ nl scope --base d a.nl
  nl: d: Is a directory
  [2]

The failure path's exit code is nl check's (10 §2), floored to 1: a resource limit (expand/limit) exits 4.

  $ nl scope --format text limit.nl
  limit.nl:6:3 error expand/limit: expansion of `spin` exceeded the limit of 100000 expansion steps
  untyped: limit.nl
  files: limit.nl
  target: ocaml
  1 errors, 0 warnings
  [4]

--max-diagnostics on the failure path truncates as nl check does.

  $ cat > two.nl <<'NL'
  > (fn oops ((n : int)) : string n)
  > (fn oops2 ((n : int)) : string n)
  > NL
  $ nl scope --format json --deterministic --max-diagnostics 1 two.nl
  {"schema":1,"code":"type/mismatch","severity":"error","message":"expected string, found int","explanation":"A branch must have the type the context requires; the found type is not it.","span":{"file":"two.nl","start":30,"end":31,"line":1,"col":31,"end_line":1,"end_col":32,"path":[0,5]},"secondary":[{"span":{"file":"two.nl","start":23,"end":29,"line":1,"col":24,"end_line":1,"end_col":30,"path":[0,4]},"label":"return type string declared here"}],"expected":"string","actual":"int","env":[{"name":"n","type":"int"}],"fixes":[{"title":"annotate or change the expression to string","applicability":"hint","class":"local","edits":[]}],"related":{"doc":"nl-docs#type/mismatch","see":["type/ambiguous"]},"root_cause_id":"5d5a19"}
  {"scope":1,"files":["two.nl"],"target":"ocaml","untyped":["two.nl"],"imports":{"modules":[],"items":0,"shims":[],"targets":[],"audited":[],"paid":[],"catch":[],"countable":[],"target_bound":{"ocaml":[],"melange":[]}},"sql":{"pg":{"read":0,"write":0,"read_vals":[],"write_vals":[],"exec":0,"exec_count":0,"fetch":0,"transaction":0,"generated":[]},"mssql":{"read":0,"write":0,"batch":0,"read_vals":[],"write_vals":[],"exec":0,"exec_count":0,"fetch":0,"transaction":0,"generated":[]},"queries":{},"routes":{},"unrouted":[]},"connections":{},"network":{"Eio.Net.listen":0,"Eio.Net.accept":0,"Eio.Net.connect":0,"Ui.fetch":0,"Ui.load":0,"Web.serve":0,"Web.serve-flow":0,"Web.serve-stdio":0,"https_clients":0,"https_sends":0,"https_test_clients":0,"https_with_quota":0,"shim_net_heuristic":[]},"routes":{"names":[],"methods":{"Get":0,"Head":0,"Post":0,"Put":0,"Patch":0,"Delete":0}},"secrets":{"Secret.of-string":0,"Secret.of-env?":0,"Secret.reveal":0},"state":{"vals":[],"makers":{"Bounded.Cache.make":0,"Bounded.Queue.make":0,"Eio.Flight.make":0,"Eio.Disk.make":0,"Eio.Semaphore.make":0,"Mutex.new":0,"Atomic.make":0,"Lazy.cell":0,"Hashtbl.create":0,"Stream.make":0,"Quota.make":0},"locks":0,"flights":0},"typestate":{"once":[],"tracked":[],"transitions":[]},"allows":{"names":{},"reasons":[],"total":0},"trust":{"assumed":0,"nli_refined":0,"partial":0,"unsafe_sendable":0,"audited":0,"lint_allowed":0,"provenance":0,"partial_fns":[],"provenance_items":{},"provenance_nli":[],"sql_items":[]},"tests":{"test":0,"test_io":0,"property":0,"example":0,"fns":0,"contracted":0,"refined_types":0}}
  {"summary":{"errors":2,"warnings":0,"suppressed":1,"trust":{"assumed":0,"nli_refined":0,"partial":0,"unsafe_sendable":0,"audited":0,"lint_allowed":0,"provenance":0},"contracts":{"fns":0,"contracted":0,"refined_types":0},"truncated":true,"ok":false}}
  [1]
