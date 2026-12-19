nl examples (05 §4): the files examples/index.tsv lists, with their topics.

  $ nl examples --topic modules --format text
  examples/mods.nl — modules
  $ nl examples --topic wrap --format text
  examples/0002-wrapped.nl — wrap
  $ nl examples --topic lists --format json --deterministic
  {"topic":"lists","examples":[{"name":"0001-sum","path":"examples/0001-sum.nl","topics":["lists","errors"],"source":"(fn sum ((l : (list int))) : int\n  (match l\n    ([] 0)\n    ((:: h t) (+ h (sum t)))))\n"}]}
  {"summary":{"errors":0,"warnings":0,"suppressed":0,"trust":{"assumed":0,"nli_refined":0,"partial":0,"unsafe_sendable":0,"audited":0,"lint_allowed":0,"provenance":0},"contracts":{"fns":0,"contracted":0,"refined_types":0},"truncated":false,"ok":true}}
  $ nl examples --format text
  examples/0001-sum.nl — lists, errors
  examples/0002-wrapped.nl — wrap
  examples/mods.nl — modules
  $ nl examples --topic nothing --format json --deterministic
  {"topic":"nothing","examples":[]}
  {"summary":{"errors":0,"warnings":0,"suppressed":0,"trust":{"assumed":0,"nli_refined":0,"partial":0,"unsafe_sendable":0,"audited":0,"lint_allowed":0,"provenance":0},"contracts":{"fns":0,"contracted":0,"refined_types":0},"truncated":false,"ok":true}}
  $ mkdir empty
  $ nl examples --root empty --format json --deterministic
  {"topic":null,"examples":[]}
  {"summary":{"errors":0,"warnings":0,"suppressed":0,"trust":{"assumed":0,"nli_refined":0,"partial":0,"unsafe_sendable":0,"audited":0,"lint_allowed":0,"provenance":0},"contracts":{"fns":0,"contracted":0,"refined_types":0},"truncated":false,"ok":true}}
  $ nl examples --root empty --format text
  $ nl examples --root nope
  nl: nope: no such directory
  [2]

nl vocab lists the derivers and the prelude's bindings.

  $ nl vocab --format json | grep -o '"derivers":.*,"bindings"'
  "derivers":[{"name":"show","examples":["(derive show)"],"generates":["pp-T","show-T"]},{"name":"eq","examples":["(derive eq)"],"generates":["equal-T"]},{"name":"compare","examples":["(derive compare)"],"generates":["compare-T"]},{"name":"hash","examples":["(derive hash)"],"generates":["hash-fold-T","hash-T"]},{"name":"yojson","examples":["(derive yojson)"],"generates":["T-to-yojson","T-of-yojson"]},{"name":"sexp","examples":["(derive sexp)"],"generates":["T-to-sexp","T-of-sexp"]},{"name":"gen","examples":["(derive gen)"],"generates":["gen-T"]},{"name":"of-req-json","examples":["(derive of-req-json)"],"generates":["T-of-req-json"]},{"name":"to-req-json","examples":["(derive to-req-json)"],"generates":["T-to-req-json"]},{"name":"route-params","examples":["(derive route-params)"],"generates":["T-route-params"]},{"name":"sql-params","examples":["(derive sql-params)"],"generates":["T-to-sql","T-sql-types"]},{"name":"sql-row","examples":["(derive sql-row)"],"generates":["T-of-sql"]},{"name":"sql-conflict","examples":["(derive sql-conflict)"],"generates":["T-of-sql"]}],"bindings"
  $ nl vocab --format json | grep -c '"name":"List.map","type":"'
  1

nl sig reports modules, functors and signatures.

  $ nl sig --format text sigs.nl
  val f : (-> int int)
  sig ORD : (sig (type t) (val compare : (-> t t int)))
  module IntOrd : (sig (type t int) (val compare : (-> int int int)))
  functor Max : (functor ((O ORD)) (sig (val max : (-> O.t O.t O.t))))
  type point : (type point (record (x : int) (y : int)))
  val equal-point : (-> point point bool)

nl audit --provenance: one line per escape call and per used .nli item whose shape needed its audit, in source order (an audited item with no provenance shape, g, is not listed).

  $ cat > p.nli <<'EOF'
  > (val f : (-> Req.text string) (audit "trusted"))
  > (val g : (-> int int) (audit "trusted"))
  > EOF
  $ cat > prov.nl <<'EOF'
  > (import X (ocaml "p.nli"))
  > (fn a ((t : Req.text)) : string (Req.unchecked t))
  > (fn b ((s : string)) : Html.t (Html.raw s))
  > (fn c ((s : Secret.t)) : string (Secret.reveal s))
  > (fn d ((t : Req.text)) : string (^ (X.f t) (X.f t)))
  > (fn e ((n : int)) : int (X.g n))
  > EOF
  $ nl audit --provenance --format json prov.nl
  {"kind":"unchecked","file":"prov.nl","line":2,"col":34,"item":"Req.unchecked"}
  {"kind":"raw","file":"prov.nl","line":3,"col":32,"item":"Html.raw"}
  {"kind":"reveal","file":"prov.nl","line":4,"col":34,"item":"Secret.reveal"}
  {"kind":"nli","file":"prov.nl","line":5,"col":37,"item":"X.f","reason":"trusted"}
  $ nl audit --provenance --format text prov.nl
  unchecked prov.nl:2:34 Req.unchecked
  raw prov.nl:3:32 Html.raw
  reveal prov.nl:4:34 Secret.reveal
  nli prov.nl:5:37 X.f "trusted"
  $ nl check --format json --deterministic prov.nl
  {"summary":{"errors":0,"warnings":0,"suppressed":0,"trust":{"assumed":0,"nli_refined":0,"partial":0,"unsafe_sendable":0,"audited":0,"lint_allowed":0,"provenance":4},"contracts":{"fns":5,"contracted":0,"refined_types":0},"truncated":false,"ok":true}}
