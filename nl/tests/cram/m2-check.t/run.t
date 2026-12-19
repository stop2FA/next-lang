One minimal rejecting (or warning) file per type-checker code; the full NDJSON pins the shape (10 §1, §6).

  $ nl check --format json --deterministic emit-name-collision.nl
  {"schema":1,"code":"emit/name-collision","severity":"error","message":"empty? and is_empty both map to the OCaml name is_empty","explanation":"Two nl names in one scope map to the same OCaml name; the emitter does not guess which one to rename.","span":{"file":"emit-name-collision.nl","start":71,"end":78,"line":2,"col":33,"end_line":2,"end_col":40,"path":[1]},"secondary":[{"span":{"file":"emit-name-collision.nl","start":30,"end":37,"line":1,"col":31,"end_line":1,"end_col":38,"path":[0]},"label":"empty? is defined here and also maps to is_empty"}],"fixes":[{"title":"rename is_empty or empty?","applicability":"maybe","class":"local","edits":[]}],"related":{"doc":"nl-docs#emit/name-collision","see":[]},"root_cause_id":"1d649d"}
  {"summary":{"errors":1,"warnings":0,"suppressed":0,"trust":{"assumed":0,"nli_refined":0,"partial":0,"unsafe_sendable":0,"audited":0,"lint_allowed":0,"provenance":0},"contracts":{"fns":2,"contracted":0,"refined_types":0},"truncated":false,"ok":false}}
  [1]
  $ nl check --format json --deterministic emit-unknown-library.nl
  {"schema":1,"code":"emit/unknown-library","severity":"error","message":"library nosuchlib is not in the prelude's library table","explanation":"A (require ..) name must be listed in the prelude's library table (prelude/libraries.sexp) so that it maps to a findlib library.","span":{"file":"emit-unknown-library.nl","start":0,"end":19,"line":1,"col":1,"end_line":1,"end_col":20,"path":[0]},"fixes":[{"title":"require one of: eio eio_main yojson sexplib0 qcheck-core qcheck unix zarith pgx pgx_unix re","applicability":"hint","class":"local","edits":[]}],"related":{"doc":"nl-docs#emit/unknown-library","see":[]},"root_cause_id":"bdb8b0"}
  {"summary":{"errors":1,"warnings":0,"suppressed":0,"trust":{"assumed":0,"nli_refined":0,"partial":0,"unsafe_sendable":0,"audited":0,"lint_allowed":0,"provenance":0},"contracts":{"fns":0,"contracted":0,"refined_types":0},"truncated":false,"ok":false}}
  [1]
  $ nl check --format json --deterministic emit-unsupported.nl
  {"schema":1,"code":"emit/unsupported","severity":"error","message":"file signature mentions inner module Nel; this is not supported","explanation":"The construct has no OCaml lowering; emitting something else would silently change the program.","span":{"file":"emit-unsupported.nl","start":0,"end":49,"line":1,"col":1,"end_line":1,"end_col":50,"path":[0]},"fixes":[{"title":"rewrite without this construct","applicability":"hint","class":"local","edits":[]}],"related":{"doc":"nl-docs#emit/unsupported","see":[]},"root_cause_id":"fc6819"}
  {"summary":{"errors":1,"warnings":0,"suppressed":0,"trust":{"assumed":0,"nli_refined":0,"partial":0,"unsafe_sendable":0,"audited":0,"lint_allowed":0,"provenance":0},"contracts":{"fns":2,"contracted":0,"refined_types":0},"truncated":false,"ok":false}}
  [1]
  $ nl check --format json --deterministic error-ctor-clash.nl
  {"schema":1,"code":"error/ctor-clash","severity":"error","message":"NotFound is a declared constructor of type t and is also used as an error-row tag","explanation":"A name cannot be both a constructor of a declared variant type and an error-row tag in one file; the two would be indistinguishable in patterns.","span":{"file":"error-ctor-clash.nl","start":22,"end":85,"line":2,"col":1,"end_line":2,"end_col":64,"path":[1]},"fixes":[{"title":"rename the row tag NotFound or the constructor NotFound","applicability":"hint","class":"local","edits":[]}],"related":{"doc":"nl-docs#error/ctor-clash","see":[]},"root_cause_id":"06e67e"}
  {"summary":{"errors":1,"warnings":0,"suppressed":0,"trust":{"assumed":0,"nli_refined":0,"partial":0,"unsafe_sendable":0,"audited":0,"lint_allowed":0,"provenance":0},"contracts":{"fns":0,"contracted":0,"refined_types":0},"truncated":false,"ok":false}}
  [1]
  $ nl check --format json --deterministic error-row-nonexhaustive.nl
  {"schema":1,"code":"error/row-nonexhaustive","severity":"error","message":"match on (result int (| (Invalid string) NotFound)) leaves (Invalid _) unhandled","explanation":"A match on a result must cover every constructor in its error row, or forward the rest with a catch-all.","span":{"file":"error-row-nonexhaustive.nl","start":65,"end":106,"line":2,"col":3,"end_line":2,"end_col":44,"path":[0,5]},"expected":"(Error (Invalid _)) | (Error NotFound)","actual":"(Error NotFound)","missing":["(Error (Invalid _))"],"fixes":[{"title":"add arm for Invalid","applicability":"machine-applicable","class":"local","edits":[{"file":"error-row-nonexhaustive.nl","path":[0,5,3],"insert_after":"((Error (Invalid _)) (todo \"Invalid\"))"}]},{"title":"forward the remaining row","applicability":"maybe","class":"local","edits":[{"file":"error-row-nonexhaustive.nl","path":[0,5,3],"insert_after":"((Error e) (Error e))"}]}],"related":{"doc":"nl-docs#error/row-nonexhaustive","see":["total/nonexhaustive","error/row-open-in-sig"]},"root_cause_id":"c25372"}
  {"summary":{"errors":1,"warnings":0,"suppressed":0,"trust":{"assumed":0,"nli_refined":0,"partial":0,"unsafe_sendable":0,"audited":0,"lint_allowed":0,"provenance":0},"contracts":{"fns":0,"contracted":0,"refined_types":0},"truncated":false,"ok":false}}
  [1]
  $ nl check --format json --deterministic error-row-open-in-sig.nl
  {"schema":1,"code":"error/row-open-in-sig","severity":"error","message":"fn f returns (| A) but its body can produce (| A (B int))","explanation":"Top-level fn and sig items state a closed error row; a body that can produce a tag the signature does not list would make the row open, so the signature must list every tag.","span":{"file":"error-row-open-in-sig.nl","start":63,"end":76,"line":2,"col":25,"end_line":2,"end_col":38,"path":[0,5,3]},"expected":"(| A)","actual":"(| A (B int))","fixes":[{"title":"declare the row (| A (B int))","applicability":"machine-applicable","class":"local","edits":[{"file":"error-row-open-in-sig.nl","path":[0,4,2],"replace":"(| A (B int))"}]}],"related":{"doc":"nl-docs#error/row-open-in-sig","see":[]},"root_cause_id":"12f0ff"}
  {"summary":{"errors":1,"warnings":0,"suppressed":0,"trust":{"assumed":0,"nli_refined":0,"partial":0,"unsafe_sendable":0,"audited":0,"lint_allowed":0,"provenance":0},"contracts":{"fns":0,"contracted":0,"refined_types":0},"truncated":false,"ok":false}}
  [1]
  $ nl check --format json --deterministic error-row-payload-mismatch.nl
  {"schema":1,"code":"error/row-payload-mismatch","severity":"error","message":"error tag A carries string here but int at its first use","explanation":"Row tags are structural: a tag is identified by its name and payload type, so every use of one tag in a file carries the same payload type.","span":{"file":"error-row-payload-mismatch.nl","start":60,"end":125,"line":2,"col":1,"end_line":2,"end_col":66,"path":[1]},"expected":"int","actual":"string","fixes":[{"title":"use one payload type for A: row tags are structural, one payload per file","applicability":"hint","class":"local","edits":[]}],"related":{"doc":"nl-docs#error/row-payload-mismatch","see":[]},"root_cause_id":"ff4a10"}
  {"summary":{"errors":1,"warnings":0,"suppressed":0,"trust":{"assumed":0,"nli_refined":0,"partial":0,"unsafe_sendable":0,"audited":0,"lint_allowed":0,"provenance":0},"contracts":{"fns":0,"contracted":0,"refined_types":0},"truncated":false,"ok":false}}
  [1]
  $ nl check --format json --deterministic --strict error-string-row.nl
  {"schema":1,"code":"error/string-row","severity":"warning","message":"f uses (result T string); prefer a typed error row","explanation":"(result T string) is allowed for quick code, but a string error cannot be matched exhaustively; strict mode asks for a typed error row.","span":{"file":"error-string-row.nl","start":0,"end":52,"line":1,"col":1,"end_line":1,"end_col":53,"path":[0]},"fixes":[{"title":"declare an error row such as (| (Failed string)) instead of string","applicability":"hint","class":"local","edits":[]}],"related":{"doc":"nl-docs#error/string-row","see":[]},"root_cause_id":"aba700"}
  {"summary":{"errors":0,"warnings":1,"suppressed":0,"trust":{"assumed":0,"nli_refined":0,"partial":0,"unsafe_sendable":0,"audited":0,"lint_allowed":0,"provenance":0},"contracts":{"fns":1,"contracted":0,"refined_types":0},"truncated":false,"ok":true}}
  $ nl check --format json --deterministic error-unused-tag.nl
  {"schema":1,"code":"error/unused-tag","severity":"warning","message":"fn f declares error tag B, which its body never produces","explanation":"A declared error row lists a tag the body can never produce; callers would have to handle an error that cannot happen.","span":{"file":"error-unused-tag.nl","start":0,"end":51,"line":1,"col":1,"end_line":1,"end_col":52,"path":[0,4,2]},"fixes":[{"title":"declare the row (| A)","applicability":"maybe","class":"local","edits":[{"file":"error-unused-tag.nl","path":[0,4,2],"replace":"(| A)"}]}],"related":{"doc":"nl-docs#error/unused-tag","see":[]},"root_cause_id":"d14d41"}
  {"summary":{"errors":0,"warnings":1,"suppressed":0,"trust":{"assumed":0,"nli_refined":0,"partial":0,"unsafe_sendable":0,"audited":0,"lint_allowed":0,"provenance":0},"contracts":{"fns":1,"contracted":0,"refined_types":0},"truncated":false,"ok":true}}
  $ nl check --format json --deterministic parse-bad-form.nl
  {"schema":1,"code":"parse/bad-form","severity":"error","message":"malformed `record`: expected {f:ident expr ...} or {r:expr with f:ident expr ...}","explanation":"The form does not match the shape its head requires.","span":{"file":"parse-bad-form.nl","start":13,"end":20,"line":1,"col":14,"end_line":1,"end_col":21,"path":[0,4]},"expected":"{f:ident expr ...} or {r:expr with f:ident expr ...}","fixes":[{"title":"write it as {f:ident expr ...} or {r:expr with f:ident expr ...}","applicability":"hint","class":"local","edits":[]}],"related":{"doc":"nl-docs#parse/bad-form","see":[]},"root_cause_id":"00a11c"}
  {"summary":{"errors":1,"warnings":0,"suppressed":0,"trust":{"assumed":0,"nli_refined":0,"partial":0,"unsafe_sendable":0,"audited":0,"lint_allowed":0,"provenance":0},"contracts":{"fns":0,"contracted":0,"refined_types":0},"truncated":false,"ok":false}}
  [1]
  $ nl check --format json --deterministic parse-duplicate-binder.nl
  {"schema":1,"code":"parse/duplicate-binder","severity":"error","message":"`x` is bound twice in this pattern","explanation":"A pattern may bind each name once; a repeated name would make the binding ambiguous.","span":{"file":"parse-duplicate-binder.nl","start":18,"end":19,"line":1,"col":19,"end_line":1,"end_col":20,"path":[0,2,1,0]},"fixes":[{"title":"rename one of the two `x` binders","applicability":"hint","class":"local","edits":[]}],"related":{"doc":"nl-docs#parse/duplicate-binder","see":[]},"root_cause_id":"e244fd"}
  {"summary":{"errors":1,"warnings":0,"suppressed":0,"trust":{"assumed":0,"nli_refined":0,"partial":0,"unsafe_sendable":0,"audited":0,"lint_allowed":0,"provenance":0},"contracts":{"fns":0,"contracted":0,"refined_types":0},"truncated":false,"ok":false}}
  [1]
  $ nl check --format json --deterministic total-nonexhaustive.nl
  {"schema":1,"code":"total/nonexhaustive","severity":"error","message":"match on shape misses 2 cases","explanation":"Every constructor of the scrutinee type must be handled or covered by a wildcard.","span":{"file":"total-nonexhaustive.nl","start":114,"end":153,"line":3,"col":3,"end_line":3,"end_col":42,"path":[1,5]},"secondary":[{"span":{"file":"total-nonexhaustive.nl","start":0,"end":80,"line":1,"col":1,"end_line":1,"end_col":81,"path":[0]},"label":"type shape declared here"}],"expected":"shape","actual":"(Circle _) | (Rect _ _)","missing":["(Tri _ _ _)","Empty"],"fixes":[{"title":"add arms for Tri and Empty","applicability":"machine-applicable","class":"local","edits":[{"file":"total-nonexhaustive.nl","path":[1,5,3],"insert_after":"((Tri _ _ _) (todo \"Tri\")) (Empty (todo \"Empty\"))"}]},{"title":"add wildcard","applicability":"maybe","class":"local","edits":[{"file":"total-nonexhaustive.nl","path":[1,5,3],"insert_after":"(_ (todo \"rest\"))"}]}],"related":{"doc":"nl-docs#total/nonexhaustive","see":["total/redundant-arm"]},"root_cause_id":"874c8e"}
  {"summary":{"errors":1,"warnings":0,"suppressed":0,"trust":{"assumed":0,"nli_refined":0,"partial":0,"unsafe_sendable":0,"audited":0,"lint_allowed":0,"provenance":0},"contracts":{"fns":0,"contracted":0,"refined_types":0},"truncated":false,"ok":false}}
  [1]
  $ nl check --format json --deterministic total-redundant-arm.nl
  {"schema":1,"code":"total/redundant-arm","severity":"error","message":"arm 3 is unreachable","explanation":"An arm whose pattern is covered by the unguarded arms before it can never run; it usually signals a mistaken pattern or arm order.","span":{"file":"total-redundant-arm.nl","start":53,"end":58,"line":1,"col":54,"end_line":1,"end_col":59,"path":[0,5,4]},"fixes":[{"title":"delete the arm","applicability":"machine-applicable","class":"local","edits":[{"file":"total-redundant-arm.nl","path":[0,5,4],"delete":true}]}],"related":{"doc":"nl-docs#total/redundant-arm","see":[]},"root_cause_id":"031ce2"}
  {"summary":{"errors":1,"warnings":0,"suppressed":0,"trust":{"assumed":0,"nli_refined":0,"partial":0,"unsafe_sendable":0,"audited":0,"lint_allowed":0,"provenance":0},"contracts":{"fns":0,"contracted":0,"refined_types":0},"truncated":false,"ok":false}}
  [1]
  $ nl check --format json --deterministic total-refutable-let.nl
  {"schema":1,"code":"total/refutable-let","severity":"error","message":"`let` pattern may fail to match; use `match`","explanation":"let and let? bindings must be irrefutable; a pattern that can fail to match needs a match with an arm for the failure.","span":{"file":"total-refutable-let.nl","start":20,"end":28,"line":1,"col":21,"end_line":1,"end_col":29,"path":[0,4,1,0,0]},"fixes":[{"title":"bind with (match e ((Some y) body) (_ ...)) instead of `let`","applicability":"hint","class":"local","edits":[]}],"related":{"doc":"nl-docs#total/refutable-let","see":[]},"root_cause_id":"6832d7"}
  {"summary":{"errors":1,"warnings":0,"suppressed":0,"trust":{"assumed":0,"nli_refined":0,"partial":0,"unsafe_sendable":0,"audited":0,"lint_allowed":0,"provenance":0},"contracts":{"fns":0,"contracted":0,"refined_types":0},"truncated":false,"ok":false}}
  [1]
  $ nl check --format json --deterministic total-todo.nl
  {"schema":1,"code":"total/todo","severity":"warning","message":"todo: later","explanation":"A (todo ...) type-checks at any type but aborts at runtime; it is a stub that must be replaced before the program is finished.","span":{"file":"total-todo.nl","start":24,"end":38,"line":1,"col":25,"end_line":1,"end_col":39,"path":[0,5]},"fixes":[{"title":"replace the (todo ...) with an implementation","applicability":"hint","class":"local","edits":[]}],"related":{"doc":"nl-docs#total/todo","see":[]},"root_cause_id":"14adb1"}
  {"summary":{"errors":0,"warnings":1,"suppressed":0,"trust":{"assumed":0,"nli_refined":0,"partial":0,"unsafe_sendable":0,"audited":0,"lint_allowed":0,"provenance":0},"contracts":{"fns":1,"contracted":0,"refined_types":0},"truncated":false,"ok":true}}
  $ nl check --format json --deterministic type-ambiguous.nl
  {"schema":1,"code":"type/ambiguous","severity":"error","message":"the type (ref (list a)) of r is not fully determined; its expression is not a value, so it cannot be polymorphic","explanation":"A top-level value whose expression is not a syntactic value cannot be polymorphic (value restriction), so every type variable in its type must be fixed by an annotation.","span":{"file":"type-ambiguous.nl","start":0,"end":33,"line":1,"col":1,"end_line":1,"end_col":34,"path":[0]},"actual":"(ref (list a))","fixes":[{"title":"annotate r with a type that has no type variables","applicability":"hint","class":"local","edits":[]}],"related":{"doc":"nl-docs#type/ambiguous","see":[]},"root_cause_id":"2fd797"}
  {"summary":{"errors":1,"warnings":0,"suppressed":0,"trust":{"assumed":0,"nli_refined":0,"partial":0,"unsafe_sendable":0,"audited":0,"lint_allowed":0,"provenance":0},"contracts":{"fns":0,"contracted":0,"refined_types":0},"truncated":false,"ok":false}}
  [1]
  $ nl check --format json --deterministic type-arity.nl
  {"schema":1,"code":"type/arity","severity":"error","message":"- takes 2 arguments, 1 given; unary minus is (neg a)","explanation":"A function, constructor or type is applied to exactly the number of arguments it declares; unary minus is spelled (neg a), not (- a).","span":{"file":"type-arity.nl","start":13,"end":18,"line":1,"col":14,"end_line":1,"end_col":19,"path":[0,4]},"fixes":[{"title":"use (neg a)","applicability":"machine-applicable","class":"local","edits":[{"file":"type-arity.nl","path":[0,4],"replace":"(neg 1)"}]}],"related":{"doc":"nl-docs#type/arity","see":[]},"root_cause_id":"e27a83"}
  {"summary":{"errors":1,"warnings":0,"suppressed":0,"trust":{"assumed":0,"nli_refined":0,"partial":0,"unsafe_sendable":0,"audited":0,"lint_allowed":0,"provenance":0},"contracts":{"fns":0,"contracted":0,"refined_types":0},"truncated":false,"ok":false}}
  [1]
  $ nl check --format json --deterministic type-mismatch.nl
  {"schema":1,"code":"type/mismatch","severity":"error","message":"expected (option int), found int","explanation":"A branch must have the type the context requires; the found type is not it.","span":{"file":"type-mismatch.nl","start":38,"end":39,"line":2,"col":3,"end_line":2,"end_col":4,"path":[0,5]},"secondary":[{"span":{"file":"type-mismatch.nl","start":23,"end":35,"line":1,"col":24,"end_line":1,"end_col":36,"path":[0,4]},"label":"return type (option int) declared here"}],"expected":"(option int)","actual":"int","env":[{"name":"n","type":"int"}],"fixes":[{"title":"wrap in Some","applicability":"machine-applicable","class":"local","edits":[{"file":"type-mismatch.nl","path":[0,5],"replace":"(Some n)"}]}],"related":{"doc":"nl-docs#type/mismatch","see":["type/ambiguous"]},"root_cause_id":"5d5a19"}
  {"summary":{"errors":1,"warnings":0,"suppressed":0,"trust":{"assumed":0,"nli_refined":0,"partial":0,"unsafe_sendable":0,"audited":0,"lint_allowed":0,"provenance":0},"contracts":{"fns":0,"contracted":0,"refined_types":0},"truncated":false,"ok":false}}
  [1]
  $ nl check --format json --deterministic type-missing-field.nl
  {"schema":1,"code":"type/missing-field","severity":"error","message":"record p is missing field y","explanation":"A record construction lists every field of exactly one record type, once; field names select the record type, so an unknown name has no meaning.","span":{"file":"type-missing-field.nl","start":49,"end":54,"line":2,"col":12,"end_line":2,"end_col":17,"path":[1,4]},"missing":["y"],"fixes":[{"title":"add fields y","applicability":"hint","class":"local","edits":[{"file":"type-missing-field.nl","path":[1,4,1],"insert_after":"y <hole>"}]}],"related":{"doc":"nl-docs#type/missing-field","see":[]},"root_cause_id":"f4bf2c"}
  {"summary":{"errors":1,"warnings":0,"suppressed":0,"trust":{"assumed":0,"nli_refined":0,"partial":0,"unsafe_sendable":0,"audited":0,"lint_allowed":0,"provenance":0},"contracts":{"fns":0,"contracted":0,"refined_types":0},"truncated":false,"ok":false}}
  [1]
  $ nl check --format json --deterministic type-missing-item.nl
  {"schema":1,"code":"type/missing-item","severity":"error","message":"the module lacks val f, which its signature requires","explanation":"A module with a signature must define every value, type and macro the signature lists; the signature is the module's contract, so a missing item would leave its users with nothing to call.","span":{"file":"type-missing-item.nl","start":0,"end":55,"line":1,"col":1,"end_line":1,"end_col":56,"path":[0]},"secondary":[{"span":{"file":"type-missing-item.nl","start":20,"end":21,"line":1,"col":21,"end_line":1,"end_col":22,"path":[0,2,1]},"label":"declared in signature here"}],"fixes":[{"title":"define val f in the module","applicability":"hint","class":"local","edits":[]}],"related":{"doc":"nl-docs#type/missing-item","see":[]},"root_cause_id":"358be6"}
  {"summary":{"errors":1,"warnings":0,"suppressed":0,"trust":{"assumed":0,"nli_refined":0,"partial":0,"unsafe_sendable":0,"audited":0,"lint_allowed":0,"provenance":0},"contracts":{"fns":0,"contracted":0,"refined_types":0},"truncated":false,"ok":false}}
  [1]
  $ nl check --format json --deterministic type-not-comparable.nl
  {"schema":1,"code":"type/not-comparable","severity":"error","message":"= cannot compare values of type (-> a a): it contains a function type","explanation":"Polymorphic equality and ordering are rejected on functions, mutable data, atomics, mutexes and abstract types, where structural comparison is meaningless or breaks abstraction; compare a projection or derive eq/compare.","span":{"file":"type-not-comparable.nl","start":14,"end":47,"line":1,"col":15,"end_line":1,"end_col":48,"path":[0,4]},"actual":"(-> a a)","fixes":[{"title":"compare a projection, or use the type's equal/compare function (derive eq compare)","applicability":"hint","class":"local","edits":[]}],"related":{"doc":"nl-docs#type/not-comparable","see":[]},"root_cause_id":"61c0d0"}
  {"summary":{"errors":1,"warnings":0,"suppressed":0,"trust":{"assumed":0,"nli_refined":0,"partial":0,"unsafe_sendable":0,"audited":0,"lint_allowed":0,"provenance":0},"contracts":{"fns":0,"contracted":0,"refined_types":0},"truncated":false,"ok":false}}
  [1]
  $ nl check --format json --deterministic type-occurs.nl
  {"schema":1,"code":"type/occurs","severity":"error","message":"infinite type: (-> a b) would contain itself","explanation":"A type cannot contain itself; the expression would need an infinite type such as a = (-> a b).","span":{"file":"type-occurs.nl","start":33,"end":34,"line":1,"col":34,"end_line":1,"end_col":35,"path":[0,4,2,1]},"env":[{"name":"x","type":"(-> a b)"}],"fixes":[{"title":"annotate the expression or a parameter to break the cycle","applicability":"hint","class":"local","edits":[]}],"related":{"doc":"nl-docs#type/occurs","see":[]},"root_cause_id":"0030a5"}
  {"summary":{"errors":1,"warnings":0,"suppressed":0,"trust":{"assumed":0,"nli_refined":0,"partial":0,"unsafe_sendable":0,"audited":0,"lint_allowed":0,"provenance":0},"contracts":{"fns":0,"contracted":0,"refined_types":0},"truncated":false,"ok":false}}
  [1]
  $ nl check --format json --deterministic type-reserved-binder.nl
  {"schema":1,"code":"type/reserved-binder","severity":"error","message":"parameter result is reserved by (ensures); rename it","explanation":"An (ensures ...) predicate refers to the return value as result, so no parameter of that fn may use the name; it would silently be shadowed.","span":{"file":"type-reserved-binder.nl","start":8,"end":14,"line":1,"col":9,"end_line":1,"end_col":15,"path":[0,2,0,0]},"fixes":[{"title":"rename the parameter, and its uses, to something other than result","applicability":"hint","class":"local","edits":[]}],"related":{"doc":"nl-docs#type/reserved-binder","see":[]},"root_cause_id":"45ce74"}
  {"summary":{"errors":1,"warnings":0,"suppressed":0,"trust":{"assumed":0,"nli_refined":0,"partial":0,"unsafe_sendable":0,"audited":0,"lint_allowed":0,"provenance":0},"contracts":{"fns":0,"contracted":0,"refined_types":0},"truncated":false,"ok":false}}
  [1]
  $ nl check --format json --deterministic type-unbound.nl
  {"schema":1,"code":"type/unbound","severity":"error","message":"unbound name g","explanation":"Every name must be bound by a definition, a pattern, a parameter or the prelude before it is used; this one is bound nowhere in scope.","span":{"file":"type-unbound.nl","start":30,"end":31,"line":2,"col":7,"end_line":2,"end_col":8,"path":[0,5,1,0]},"env":[{"name":"n","type":"int"}],"fixes":[{"title":"define g or open the module that provides it","applicability":"hint","class":"local","edits":[]}],"related":{"doc":"nl-docs#type/unbound","see":[]},"root_cause_id":"36e459"}
  {"summary":{"errors":1,"warnings":0,"suppressed":0,"trust":{"assumed":0,"nli_refined":0,"partial":0,"unsafe_sendable":0,"audited":0,"lint_allowed":0,"provenance":0},"contracts":{"fns":0,"contracted":0,"refined_types":0},"truncated":false,"ok":false}}
  [1]
  $ nl check --format json --deterministic type-unknown.nl
  {"schema":1,"code":"type/unknown","severity":"error","message":"unknown type integer","explanation":"In an nl file only single-letter lowercase names are implicitly quantified type variables; any other lowercase name in type position must be a declared type, so an unknown one is most likely a typo. In an imported .nli every unapplied lowercase name the file does not declare (a builtin aside) is a type variable. A type definition may name no type variable outside its head, in either kind of file.","span":{"file":"type-unknown.nl","start":0,"end":30,"line":1,"col":1,"end_line":1,"end_col":31,"path":[0]},"fixes":[{"title":"use type int","applicability":"maybe","class":"local","edits":[{"file":"type-unknown.nl","path":[0],"replace":"(fn f ((n : int)) : int 1)"}]}],"related":{"doc":"nl-docs#type/unknown","see":[]},"root_cause_id":"49629a"}
  {"summary":{"errors":1,"warnings":0,"suppressed":0,"trust":{"assumed":0,"nli_refined":0,"partial":0,"unsafe_sendable":0,"audited":0,"lint_allowed":0,"provenance":0},"contracts":{"fns":0,"contracted":0,"refined_types":0},"truncated":false,"ok":false}}
  [1]
  $ nl check --format json --deterministic type-after-defmacro.nl
  {"schema":1,"code":"type/mismatch","severity":"error","message":"expected int, found string","explanation":"A branch must have the type the context requires; the found type is not it.","span":{"file":"type-after-defmacro.nl","start":75,"end":78,"line":4,"col":14,"end_line":4,"end_col":17,"path":[1,4]},"expected":"int","actual":"string","fixes":[{"title":"annotate or change the expression to int","applicability":"hint","class":"local","edits":[]}],"related":{"doc":"nl-docs#type/mismatch","see":["type/ambiguous"]},"root_cause_id":"6ac729"}
  {"summary":{"errors":1,"warnings":0,"suppressed":0,"trust":{"assumed":0,"nli_refined":0,"partial":0,"unsafe_sendable":0,"audited":0,"lint_allowed":0,"provenance":0},"contracts":{"fns":0,"contracted":0,"refined_types":0},"truncated":false,"ok":false}}
  [1]

Text mode renders the same data (10 §2).

  $ nl check --format text type-mismatch.nl
  type-mismatch.nl:2:3 error type/mismatch: expected (option int), found int
    fix: wrap in Some
  1 errors, 0 warnings
  [1]

Several files: each stops at its own first failing phase.

  $ nl check --format text --deterministic parse-bad-form.nl type-unbound.nl emit-name-collision.nl total-todo.nl
  parse-bad-form.nl:1:14 error parse/bad-form: malformed `record`: expected {f:ident expr ...} or {r:expr with f:ident expr ...}
    fix: write it as {f:ident expr ...} or {r:expr with f:ident expr ...}
  type-unbound.nl:2:7 error type/unbound: unbound name g
    fix: define g or open the module that provides it
  total-todo.nl:1:25 warning total/todo: todo: later
    fix: replace the (todo ...) with an implementation
  emit-name-collision.nl:2:33 error emit/name-collision: empty? and is_empty both map to the OCaml name is_empty
    fix: rename is_empty or empty?
  3 errors, 1 warnings
  [1]

A match judged while its scrutinee row is still open is re-judged once the definition's rows are
closed: here set! adds C after the match was typed.

  $ nl check --format text row-open-late.nl
  row-open-late.nl:7:35 error error/row-nonexhaustive: match on (result int (| A C)) leaves C unhandled
    fix: add arm for C
    fix: forward the remaining row
  1 errors, 0 warnings
  [1]

An open is positional, as the emitted OCaml open: it shadows the file's get defined before it (so (get x)
needs a string), while late is defined after it.

  $ nl check --format text open-positional.nl
  open-positional.nl:5:35 error type/mismatch: expected string, found int
    fix: annotate or change the expression to string
  1 errors, 0 warnings
  [1]
  $ nl check --format text open-positional-type.nl
  open-positional-type.nl:5:25 error type/mismatch: expected S.t, found t
    fix: annotate or change the expression to S.t
  open-positional-type.nl:5:44 error type/mismatch: expected string, found int
    fix: annotate or change the expression to string
  2 errors, 0 warnings
  [1]

The file signature is the first SOURCE form (03 §2.4): a sig after a leading defmacro is an
ordinary named signature.

  $ nl check --format text sig-after-defmacro.nl
  0 errors, 0 warnings

A diagnostic inside macro output gives expanded-tree paths: its spans and fix edits carry
"stage":"expanded" and the origin call site.

  $ nl check --format json --deterministic in-macro.nl
  {"schema":1,"code":"total/nonexhaustive","severity":"error","message":"match on color misses 2 cases","explanation":"Every constructor of the scrutinee type must be handled or covered by a wildcard.","span":{"file":"in-macro.nl","start":98,"end":119,"line":4,"col":23,"end_line":4,"end_col":44,"path":[1,5,3],"stage":"expanded","origin":{"macro":"cond","call_path":[1,5]}},"secondary":[{"span":{"file":"in-macro.nl","start":0,"end":31,"line":1,"col":1,"end_line":1,"end_col":32,"path":[0]},"label":"type color declared here"}],"expected":"color","actual":"Red","missing":["Green","Blue"],"fixes":[{"title":"add arms for Green and Blue","applicability":"machine-applicable","class":"local","edits":[{"file":"in-macro.nl","path":[1,5,3,2],"insert_after":"(Green (todo \"Green\")) (Blue (todo \"Blue\"))","stage":"expanded","origin":{"macro":"cond","call_path":[1,5]}}]},{"title":"add wildcard","applicability":"maybe","class":"local","edits":[{"file":"in-macro.nl","path":[1,5,3,2],"insert_after":"(_ (todo \"rest\"))","stage":"expanded","origin":{"macro":"cond","call_path":[1,5]}}]}],"related":{"doc":"nl-docs#total/nonexhaustive","see":["total/redundant-arm"]},"root_cause_id":"14d5c1"}
  {"summary":{"errors":1,"warnings":0,"suppressed":0,"trust":{"assumed":0,"nli_refined":0,"partial":0,"unsafe_sendable":0,"audited":0,"lint_allowed":0,"provenance":0},"contracts":{"fns":0,"contracted":0,"refined_types":0},"truncated":false,"ok":false}}
  [1]

A name defined twice in one scope is parse/duplicate-binder at the second definition, with the
first as secondary.

  $ nl check --format json --deterministic duplicate-definition.nl
  {"schema":1,"code":"parse/duplicate-binder","severity":"error","message":"`f` is defined twice in this scope","explanation":"A pattern may bind each name once; a repeated name would make the binding ambiguous.","span":{"file":"duplicate-definition.nl","start":31,"end":32,"line":2,"col":5,"end_line":2,"end_col":6,"path":[1,1]},"secondary":[{"span":{"file":"duplicate-definition.nl","start":4,"end":5,"line":1,"col":5,"end_line":1,"end_col":6,"path":[0,1]},"label":"`f` is first defined here"}],"fixes":[{"title":"rename or delete one of the two `f` definitions","applicability":"hint","class":"local","edits":[]}],"related":{"doc":"nl-docs#parse/duplicate-binder","see":[]},"root_cause_id":"a43348"}
  {"summary":{"errors":1,"warnings":0,"suppressed":0,"trust":{"assumed":0,"nli_refined":0,"partial":0,"unsafe_sendable":0,"audited":0,"lint_allowed":0,"provenance":0},"contracts":{"fns":0,"contracted":0,"refined_types":0},"truncated":false,"ok":false}}
  [1]

--deny-warnings makes a warning blocking (exit 1); the warning here is total/todo.

  $ nl check --format text --deny-warnings total-todo.nl
  total-todo.nl:1:25 warning total/todo: todo: later
    fix: replace the (todo ...) with an implementation
  0 errors, 1 warnings
  [1]
