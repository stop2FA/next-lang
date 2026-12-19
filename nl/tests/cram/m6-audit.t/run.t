`nl audit --parallel` (07 §9, 10 §3) lists every unsafe_sendable site and every sendable (audit ..)
item of the imported .nli files, used or not, sorted by file then offset. e6.nl is 07 §13 E6
without `bad` (with 06 §13's `nat`), plus one unsafe_sendable site; zarith.nli and sqlite3.nli
are E6's, attributes in the order (effect ambient) sendable (audit ..). Neither library is built:
the audit only checks.

  $ nl audit --parallel --format json e6.nl
  {"audit":"parallel","kind":"unsafe_sendable","span":{"file":"e6.nl","start":513,"end":569,"line":16,"col":12,"end_line":16,"end_col":68,"path":[5,5,1,0,1]},"type":"(ref int)","reason":"r is written only before the spawn"}
  {"audit":"parallel","kind":"audit","span":{"file":"sqlite3.nli","start":17,"end":140,"line":2,"col":1,"end_line":2,"end_col":124,"path":[1]},"type":"(val Sqlite3.db_open : (-> string db))","reason":"opens a fresh connection; binding keeps no OCaml globals"}
  {"audit":"parallel","kind":"audit","span":{"file":"sqlite3.nli","start":141,"end":268,"line":3,"col":1,"end_line":3,"end_col":128,"path":[2]},"type":"(val Sqlite3.exec : (-> db string unit))","reason":"sqlite3 in serialized mode; binding keeps no OCaml globals"}
  {"audit":"parallel","kind":"audit","span":{"file":"zarith.nli","start":0,"end":96,"line":1,"col":1,"end_line":1,"end_col":97,"path":[0]},"type":"(type Z.t opaque)","reason":"Zarith Z.t is immutable; all operations allocate fresh values"}
  {"audit":"parallel","kind":"audit","span":{"file":"zarith.nli","start":97,"end":163,"line":2,"col":1,"end_line":2,"end_col":67,"path":[1]},"type":"(val Z.of_int : (-> int t))","reason":"pure; no global state"}
  {"audit":"parallel","kind":"audit","span":{"file":"zarith.nli","start":164,"end":227,"line":3,"col":1,"end_line":3,"end_col":64,"path":[2]},"type":"(val Z.mul : (-> t t t))","reason":"pure; no global state"}
  $ nl audit --parallel --format text e6.nl
  unsafe_sendable (16:12) (ref int) "r is written only before the spawn"
  audit sqlite3.nli:2:1 (val Sqlite3.db_open : (-> string db)) "opens a fresh connection; binding keeps no OCaml globals"
  audit sqlite3.nli:3:1 (val Sqlite3.exec : (-> db string unit)) "sqlite3 in serialized mode; binding keeps no OCaml globals"
  audit zarith.nli:1:1 (type Z.t opaque) "Zarith Z.t is immutable; all operations allocate fresh values"
  audit zarith.nli:2:1 (val Z.of_int : (-> int t)) "pure; no global state"
  audit zarith.nli:3:1 (val Z.mul : (-> t t t)) "pure; no global state"

The summary's trust object counts the site and the five audited items (10 §2).

  $ nl check --format text e6.nl
  0 errors, 0 warnings (trust: 1 unsafe_sendable, 5 audited)

The audits are exclusive: exactly one of --partial, --refine, --parallel, --provenance, --catch and --sql.

  $ nl audit --parallel --refine e6.nl
  nl audit: choose one audit: --partial, --refine, --parallel, --provenance, --catch or --sql
  [2]

With more than one file the unsafe_sendable lines name their file (FILE: prefix), so the sites
are not ambiguous.

  $ nl audit --parallel --format text e6.nl second.nl
  e6.nl: unsafe_sendable (16:12) (ref int) "r is written only before the spawn"
  second.nl: unsafe_sendable (2:3) (ref int) "the caller owns r"
  audit sqlite3.nli:2:1 (val Sqlite3.db_open : (-> string db)) "opens a fresh connection; binding keeps no OCaml globals"
  audit sqlite3.nli:3:1 (val Sqlite3.exec : (-> db string unit)) "sqlite3 in serialized mode; binding keeps no OCaml globals"
  audit zarith.nli:1:1 (type Z.t opaque) "Zarith Z.t is immutable; all operations allocate fresh values"
  audit zarith.nli:2:1 (val Z.of_int : (-> int t)) "pure; no global state"
  audit zarith.nli:3:1 (val Z.mul : (-> t t t)) "pure; no global state"
