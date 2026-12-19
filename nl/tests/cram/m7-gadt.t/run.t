GADT constructors are structured (03 §4.4): the arrow form is parse/bad-form, and a gadt
definition in a .nli file is rejected.

  $ nl check --format json --deterministic arrow-ctor.nl
  {"schema":1,"code":"parse/bad-form","severity":"error","message":"malformed `constructor`: expected (Ctor ((x : type)*) type)","explanation":"The form does not match the shape its head requires.","span":{"file":"arrow-ctor.nl","start":18,"end":40,"line":1,"col":19,"end_line":1,"end_col":41,"path":[0,2,1]},"expected":"(Ctor ((x : type)*) type)","fixes":[{"title":"write it as (Ctor ((x : type)*) type)","applicability":"hint","class":"local","edits":[]}],"related":{"doc":"nl-docs#parse/bad-form","see":[]},"root_cause_id":"344fc0"}
  {"summary":{"errors":1,"warnings":0,"suppressed":0,"trust":{"assumed":0,"nli_refined":0,"partial":0,"unsafe_sendable":0,"audited":0,"lint_allowed":0,"provenance":0},"contracts":{"fns":0,"contracted":0,"refined_types":0},"truncated":false,"ok":false}}
  [1]
  $ nl check --format json --deterministic uses-nli.nl
  {"schema":1,"code":"parse/bad-form","severity":"error","message":"gadt definitions are not supported in .nli files in v0; declare the type opaque","explanation":"The form does not match the shape its head requires.","span":{"file":"nli-gadt.nli","start":12,"end":44,"line":1,"col":13,"end_line":1,"end_col":45,"path":[0,2]},"expected":"(type tyhead opaque attr*)","fixes":[],"related":{"doc":"nl-docs#parse/bad-form","see":[]},"root_cause_id":"a78459"}
  {"summary":{"errors":1,"warnings":0,"suppressed":0,"trust":{"assumed":0,"nli_refined":0,"partial":0,"unsafe_sendable":0,"audited":0,"lint_allowed":0,"provenance":0},"contracts":{"fns":0,"contracted":0,"refined_types":0},"truncated":false,"ok":false}}
  [1]

The declaration checks: one diagnostic per rejected constructor.

  $ nl check --format json --deterministic existential.nl
  {"schema":1,"code":"type/gadt-existential","severity":"error","message":"constructor `Pack` of `t`: type variable `a` of an argument is not in its result type t","explanation":"v0 GADTs have no existential constructors: every argument type variable is fixed by the result type, so matching never invents a type the arm cannot name.","span":{"file":"existential.nl","start":14,"end":32,"line":1,"col":15,"end_line":1,"end_col":33,"path":[0,2,1]},"fixes":[{"title":"add `a` to the result type's indices, or give the argument a concrete type","applicability":"hint","class":"local","edits":[]}],"related":{"doc":"nl-docs#type/gadt-existential","see":[]},"root_cause_id":"863aa1"}
  {"summary":{"errors":1,"warnings":0,"suppressed":0,"trust":{"assumed":0,"nli_refined":0,"partial":0,"unsafe_sendable":0,"audited":0,"lint_allowed":0,"provenance":0},"contracts":{"fns":0,"contracted":0,"refined_types":0},"truncated":false,"ok":false}}
  [1]
  $ nl check --format json --deterministic result-head.nl
  {"schema":1,"code":"type/gadt-result-head","severity":"error","message":"constructor `Int` must build (expr _); its result type is (list int)","explanation":"A GADT constructor builds the type being defined; only its indices vary, one per parameter of the type head.","span":{"file":"result-head.nl","start":21,"end":49,"line":1,"col":22,"end_line":1,"end_col":50,"path":[0,2,1]},"fixes":[{"title":"replace list with expr","applicability":"machine-applicable","class":"local","edits":[{"file":"result-head.nl","path":[0,2,1,2,0],"replace":"expr"}]}],"related":{"doc":"nl-docs#type/gadt-result-head","see":[]},"root_cause_id":"e31f23"}
  {"summary":{"errors":1,"warnings":0,"suppressed":0,"trust":{"assumed":0,"nli_refined":0,"partial":0,"unsafe_sendable":0,"audited":0,"lint_allowed":0,"provenance":0},"contracts":{"fns":0,"contracted":0,"refined_types":0},"truncated":false,"ok":false}}
  [1]
  $ nl check --format json --deterministic result-arity.nl
  {"schema":1,"code":"type/gadt-result-head","severity":"error","message":"(expr int bool) has 2 indices; `expr` takes 1","explanation":"A GADT constructor builds the type being defined; only its indices vary, one per parameter of the type head.","span":{"file":"result-arity.nl","start":21,"end":54,"line":1,"col":22,"end_line":1,"end_col":55,"path":[0,2,1]},"fixes":[{"title":"give `expr` exactly 1 index","applicability":"hint","class":"local","edits":[]}],"related":{"doc":"nl-docs#type/gadt-result-head","see":[]},"root_cause_id":"e31f23"}
  {"summary":{"errors":1,"warnings":0,"suppressed":0,"trust":{"assumed":0,"nli_refined":0,"partial":0,"unsafe_sendable":0,"audited":0,"lint_allowed":0,"provenance":0},"contracts":{"fns":0,"contracted":0,"refined_types":0},"truncated":false,"ok":false}}
  [1]
  $ nl check --format json --deterministic refined-index.nl
  {"schema":1,"code":"type/gadt-refined-index","severity":"error","message":"refinement in an index of GADT `vec`: {k : int | (= k 0)}","explanation":"Index equalities are solved by the unifier and never reach SMT (06 §7.2); a refinement in an index would be erased without being checked.","span":{"file":"refined-index.nl","start":37,"end":73,"line":2,"col":23,"end_line":2,"end_col":59,"path":[1,2,1]},"fixes":[{"title":"refine a constructor argument or a function parameter instead","applicability":"hint","class":"local","edits":[]}],"related":{"doc":"nl-docs#type/gadt-refined-index","see":[]},"root_cause_id":"f20ec3"}
  {"summary":{"errors":1,"warnings":0,"suppressed":0,"trust":{"assumed":0,"nli_refined":0,"partial":0,"unsafe_sendable":0,"audited":0,"lint_allowed":0,"provenance":0},"contracts":{"fns":0,"contracted":0,"refined_types":0},"truncated":false,"ok":false}}
  [1]
  $ nl check --format json --deterministic refined-index-self.nl
  {"schema":1,"code":"type/gadt-refined-index","severity":"error","message":"refinement in an index of GADT `vec`: {k : int | (= k 0)}","explanation":"Index equalities are solved by the unifier and never reach SMT (06 §7.2); a refinement in an index would be erased without being checked.","span":{"file":"refined-index-self.nl","start":79,"end":144,"line":1,"col":80,"end_line":1,"end_col":145,"path":[2,2,2]},"fixes":[{"title":"refine a constructor argument or a function parameter instead","applicability":"hint","class":"local","edits":[]}],"related":{"doc":"nl-docs#type/gadt-refined-index","see":[]},"root_cause_id":"12082f"}
  {"summary":{"errors":1,"warnings":0,"suppressed":0,"trust":{"assumed":0,"nli_refined":0,"partial":0,"unsafe_sendable":0,"audited":0,"lint_allowed":0,"provenance":0},"contracts":{"fns":0,"contracted":0,"refined_types":0},"truncated":false,"ok":false}}
  [1]
  $ nl check --format json --deterministic refined-index-alias.nl
  {"schema":1,"code":"type/gadt-refined-index","severity":"error","message":"refinement in an index of GADT `g`: {k : int | (> k 0)}","explanation":"Index equalities are solved by the unifier and never reach SMT (06 §7.2); a refinement in an index would be erased without being checked.","span":{"file":"refined-index-alias.nl","start":64,"end":111,"line":1,"col":65,"end_line":1,"end_col":112,"path":[2]},"fixes":[{"title":"refine a constructor argument or a function parameter instead","applicability":"hint","class":"local","edits":[]}],"related":{"doc":"nl-docs#type/gadt-refined-index","see":[]},"root_cause_id":"9f7dda"}
  {"summary":{"errors":1,"warnings":0,"suppressed":0,"trust":{"assumed":0,"nli_refined":0,"partial":0,"unsafe_sendable":0,"audited":0,"lint_allowed":0,"provenance":0},"contracts":{"fns":0,"contracted":0,"refined_types":0},"truncated":false,"ok":false}}
  [1]

GADT matches outside a locally abstract context, and impossible arms: one
diagnostic each.

  $ nl check --format json --deterministic not-abstract-val.nl
  {"schema":1,"code":"type/gadt-not-abstract","severity":"error","message":"matching `Int` refines index `a` of (expr a), which is not locally abstract here","explanation":"A GADT match adds type equations that hold only in its arm, and nl adds them only on the locally abstract type variables of a top-level fn's annotation (03 §4.4), so they cannot leak. A match cannot refine an index that is a concrete or abstract type (a sig-abstract type, a functor parameter's type), a scrutinee of unknown type (annotate it), or a match outside such a fn (a lambda, a letrec, a non-fn val).","span":{"file":"not-abstract-val.nl","start":301,"end":312,"line":2,"col":48,"end_line":2,"end_col":59,"path":[1,4,2,2]},"fixes":[{"title":"match in a top-level fn annotated with (expr a)","applicability":"hint","class":"local","edits":[]}],"related":{"doc":"nl-docs#type/gadt-not-abstract","see":[]},"root_cause_id":"bf58b3"}
  {"summary":{"errors":1,"warnings":0,"suppressed":0,"trust":{"assumed":0,"nli_refined":0,"partial":0,"unsafe_sendable":0,"audited":0,"lint_allowed":0,"provenance":0},"contracts":{"fns":0,"contracted":0,"refined_types":0},"truncated":false,"ok":false}}
  [1]
  $ nl check --format json --deterministic not-abstract-unknown.nl
  {"schema":1,"code":"type/gadt-not-abstract","severity":"error","message":"the scrutinee's type is unknown where GADT constructor `Int` is matched; annotate it","explanation":"A GADT match adds type equations that hold only in its arm, and nl adds them only on the locally abstract type variables of a top-level fn's annotation (03 §4.4), so they cannot leak. A match cannot refine an index that is a concrete or abstract type (a sig-abstract type, a functor parameter's type), a scrutinee of unknown type (annotate it), or a match outside such a fn (a lambda, a letrec, a non-fn val).","span":{"file":"not-abstract-unknown.nl","start":333,"end":344,"line":2,"col":80,"end_line":2,"end_col":91,"path":[1,5,1,2,2]},"fixes":[{"title":"annotate the parameter (e : (expr a))","applicability":"hint","class":"local","edits":[]}],"related":{"doc":"nl-docs#type/gadt-not-abstract","see":[]},"root_cause_id":"a2e045"}
  {"summary":{"errors":1,"warnings":0,"suppressed":0,"trust":{"assumed":0,"nli_refined":0,"partial":0,"unsafe_sendable":0,"audited":0,"lint_allowed":0,"provenance":0},"contracts":{"fns":0,"contracted":0,"refined_types":0},"truncated":false,"ok":false}}
  [1]
  $ nl check --format json --deterministic impossible-arm.nl
  {"schema":1,"code":"total/redundant-arm","severity":"error","message":"arm 2 is impossible: `Bool` builds (expr bool), not (expr int)","explanation":"An arm whose pattern is covered by the unguarded arms before it can never run; it usually signals a mistaken pattern or arm order.","span":{"file":"impossible-arm.nl","start":306,"end":318,"line":2,"col":53,"end_line":2,"end_col":65,"path":[1,5,3]},"fixes":[{"title":"delete the arm","applicability":"machine-applicable","class":"local","edits":[{"file":"impossible-arm.nl","path":[1,5,3],"delete":true}]}],"related":{"doc":"nl-docs#total/redundant-arm","see":[]},"root_cause_id":"0601df"}
  {"summary":{"errors":1,"warnings":0,"suppressed":0,"trust":{"assumed":0,"nli_refined":0,"partial":0,"unsafe_sendable":0,"audited":0,"lint_allowed":0,"provenance":0},"contracts":{"fns":0,"contracted":0,"refined_types":0},"truncated":false,"ok":false}}
  [1]

Scope: an arm-local type leaving its arm and a row payload naming a locally
abstract type are type/escape; a skolemised index and an ended equation are type/mismatch in its
existing shape. One diagnostic each.

  $ nl check --format json --deterministic escape-match.nl
  {"schema":1,"code":"type/escape","severity":"error","message":"this match's type would mention `n'`, which exists only inside the `Cons` arm","explanation":"A type that exists only inside one match arm, or a locally abstract type of one function, would leave its scope: through the match's type, an enclosing local, or an error-row payload, which is file-wide.","span":{"file":"escape-match.nl","start":190,"end":192,"line":2,"col":62,"end_line":2,"end_col":64,"path":[3,5,1,0,1,2,1]},"fixes":[{"title":"keep values whose type mentions `n'` inside the `Cons` arm","applicability":"hint","class":"local","edits":[]}],"related":{"doc":"nl-docs#type/escape","see":[]},"root_cause_id":"25d2f1"}
  {"summary":{"errors":1,"warnings":0,"suppressed":0,"trust":{"assumed":0,"nli_refined":0,"partial":0,"unsafe_sendable":0,"audited":0,"lint_allowed":0,"provenance":0},"contracts":{"fns":0,"contracted":0,"refined_types":0},"truncated":false,"ok":false}}
  [1]
  $ nl check --format json --deterministic escape-row.nl
  {"schema":1,"code":"type/escape","severity":"error","message":"error tag `Bad`'s payload mentions `a`, a locally abstract type of `f`; row payloads are file-wide","explanation":"A type that exists only inside one match arm, or a locally abstract type of one function, would leave its scope: through the match's type, an enclosing local, or an error-row payload, which is file-wide.","span":{"file":"escape-row.nl","start":279,"end":310,"line":2,"col":26,"end_line":2,"end_col":57,"path":[1,4]},"fixes":[{"title":"give the payload of Bad a type that does not mention `a`","applicability":"hint","class":"local","edits":[]}],"related":{"doc":"nl-docs#type/escape","see":[]},"root_cause_id":"87184f"}
  {"summary":{"errors":1,"warnings":0,"suppressed":0,"trust":{"assumed":0,"nli_refined":0,"partial":0,"unsafe_sendable":0,"audited":0,"lint_allowed":0,"provenance":0},"contracts":{"fns":0,"contracted":0,"refined_types":0},"truncated":false,"ok":false}}
  [1]
  $ nl check --format json --deterministic mismatch-bad.nl
  {"schema":1,"code":"type/mismatch","severity":"error","message":"expected n', found z in (vec n b)","explanation":"A branch must have the type the context requires; the found type is not it.","span":{"file":"mismatch-bad.nl","start":213,"end":229,"line":2,"col":85,"end_line":2,"end_col":101,"path":[3,5,3,1]},"secondary":[{"span":{"file":"mismatch-bad.nl","start":172,"end":181,"line":2,"col":44,"end_line":2,"end_col":53,"path":[3,4]},"label":"return type (vec n b) declared here"}],"expected":"(vec n b)","actual":"(vec (s z) b)","env":[{"name":"x","type":"a"},{"name":"v","type":"(vec n a)"},{"name":"f","type":"(-> a b)"}],"fixes":[{"title":"annotate or change the expression to (vec n b)","applicability":"hint","class":"local","edits":[]}],"related":{"doc":"nl-docs#type/mismatch","see":["type/ambiguous"]},"root_cause_id":"8671b8"}
  {"summary":{"errors":1,"warnings":0,"suppressed":0,"trust":{"assumed":0,"nli_refined":0,"partial":0,"unsafe_sendable":0,"audited":0,"lint_allowed":0,"provenance":0},"contracts":{"fns":0,"contracted":0,"refined_types":0},"truncated":false,"ok":false}}
  [1]
  $ nl check --format json --deterministic mismatch-leak.nl
  {"schema":1,"code":"type/mismatch","severity":"error","message":"expected int, found a (the equation a = int ends with its arm)","explanation":"A branch must have the type the context requires; the found type is not it.","span":{"file":"mismatch-leak.nl","start":328,"end":329,"line":2,"col":75,"end_line":2,"end_col":76,"path":[1,5,2]},"secondary":[{"span":{"file":"mismatch-leak.nl","start":290,"end":293,"line":2,"col":37,"end_line":2,"end_col":40,"path":[1,4]},"label":"return type int declared here"}],"expected":"int","actual":"a","env":[{"name":"x","type":"a"},{"name":"e","type":"(expr a)"}],"fixes":[{"title":"annotate or change the expression to int","applicability":"hint","class":"local","edits":[]}],"related":{"doc":"nl-docs#type/mismatch","see":["type/ambiguous"]},"root_cause_id":"a3f5dd"}
  {"summary":{"errors":1,"warnings":0,"suppressed":0,"trust":{"assumed":0,"nli_refined":0,"partial":0,"unsafe_sendable":0,"audited":0,"lint_allowed":0,"provenance":0},"contracts":{"fns":0,"contracted":0,"refined_types":0},"truncated":false,"ok":false}}
  [1]

Missing cases: only the constructors possible at the scrutinee's index are named,
and the machine fix inserts exactly those; the recheck shows only total/todo warnings.

  $ nl check --format json --deterministic missing.nl
  {"schema":1,"code":"total/nonexhaustive","severity":"error","message":"match on (expr a) misses 2 cases","explanation":"Every constructor of the scrutinee type must be handled or covered by a wildcard.","span":{"file":"missing.nl","start":284,"end":363,"line":2,"col":31,"end_line":2,"end_col":110,"path":[1,5]},"secondary":[{"span":{"file":"missing.nl","start":0,"end":253,"line":1,"col":1,"end_line":1,"end_col":254,"path":[0]},"label":"type expr declared here"}],"expected":"(expr a)","actual":"(Int _) | (Bool _) | (If _ _ _)","missing":["(Add _ _)","(Eq _ _)"],"fixes":[{"title":"add arms for Add and Eq","applicability":"machine-applicable","class":"local","edits":[{"file":"missing.nl","path":[1,5,4],"insert_after":"((Add _ _) (todo \"Add\")) ((Eq _ _) (todo \"Eq\"))"}]},{"title":"add wildcard","applicability":"maybe","class":"local","edits":[{"file":"missing.nl","path":[1,5,4],"insert_after":"(_ (todo \"rest\"))"}]}],"related":{"doc":"nl-docs#total/nonexhaustive","see":["total/redundant-arm"]},"root_cause_id":"874c8e"}
  {"summary":{"errors":1,"warnings":0,"suppressed":0,"trust":{"assumed":0,"nli_refined":0,"partial":0,"unsafe_sendable":0,"audited":0,"lint_allowed":0,"provenance":0},"contracts":{"fns":0,"contracted":0,"refined_types":0},"truncated":false,"ok":false}}
  [1]
  $ cat missing.nl > m.nl
  $ nl check --apply machine-applicable --format text m.nl
  applied: 874c8e
  m.nl:13:16 warning total/todo: todo: Add
    fix: replace the (todo ...) with an implementation
  m.nl:14:15 warning total/todo: todo: Eq
    fix: replace the (todo ...) with an implementation
  0 errors, 2 warnings
  $ cat m.nl
  (type (expr a)
    (gadt (Int ((n : int)) (expr int))
      (Bool ((b : bool)) (expr bool))
      (If ((c : (expr bool)) (t : (expr a)) (e : (expr a))) (expr a))
      (Add ((l : (expr int)) (r : (expr int))) (expr int))
      (Eq ((l : (expr int)) (r : (expr int))) (expr bool))))
  
  (fn eval ((e : (expr a))) : a
    (match e
      ((Int n) n)
      ((Bool b) b)
      ((If c t f) (if (eval c) (eval t) (eval f)))
      ((Add _ _) (todo "Add"))
      ((Eq _ _) (todo "Eq"))))

An abstract index type cannot refine: `M.t` is not known outside `M`, so matching
`Int` cannot add `M.t = int`.

  $ nl check --format json --deterministic abstract-index.nl
  {"schema":1,"code":"type/gadt-not-abstract","severity":"error","message":"cannot refine index M.t of (expr M.t): M.t is abstract here","explanation":"A GADT match adds type equations that hold only in its arm, and nl adds them only on the locally abstract type variables of a top-level fn's annotation (03 §4.4), so they cannot leak. A match cannot refine an index that is a concrete or abstract type (a sig-abstract type, a functor parameter's type), a scrutinee of unknown type (annotate it), or a match outside such a fn (a lambda, a letrec, a non-fn val).","span":{"file":"abstract-index.nl","start":163,"end":174,"line":3,"col":41,"end_line":3,"end_col":52,"path":[2,5,2]},"fixes":[{"title":"export the index type transparently","applicability":"hint","class":"local","edits":[]}],"related":{"doc":"nl-docs#type/gadt-not-abstract","see":[]},"root_cause_id":"fef12b"}
  {"summary":{"errors":1,"warnings":0,"suppressed":0,"trust":{"assumed":0,"nli_refined":0,"partial":0,"unsafe_sendable":0,"audited":0,"lint_allowed":0,"provenance":0},"contracts":{"fns":0,"contracted":0,"refined_types":0},"truncated":false,"ok":false}}
  [1]

Refinements over GADTs: a refined constructor argument whose type
mentions a type variable is refine/unsupported at the constructor; a measure over a GADT is
refine/bad-measure.

  $ nl check --format json --deterministic refine-open-arg.nl
  {"schema":1,"code":"refine/unsupported","severity":"error","message":"refined argument `xs` of GADT constructor `One` mentions a type variable; v0 refines closed argument types only","explanation":"A signature invariant (06 §7.5) is proved wherever the module produces a value of its type; a sig val that holds the type where no proof reaches (under an arrow, an alias, a non-covariant parameter, a polymorphic instance) is rejected, never silently assumed. The same code rejects a refined GADT constructor argument or dependent arrow whose type mentions the constructor's type variables (06 §7.2): v0 refines closed argument types only.","span":{"file":"refine-open-arg.nl","start":19,"end":71,"line":1,"col":20,"end_line":1,"end_col":72,"path":[0,2,1]},"fixes":[{"title":"drop the refinement, or give the argument a type without type variables","applicability":"hint","class":"local","edits":[]}],"related":{"doc":"nl-docs#refine/unsupported","see":[]},"root_cause_id":"8bd8ba"}
  {"summary":{"errors":1,"warnings":0,"suppressed":0,"trust":{"assumed":0,"nli_refined":0,"partial":0,"unsafe_sendable":0,"audited":0,"lint_allowed":0,"provenance":0},"contracts":{"fns":0,"contracted":0,"refined_types":1},"truncated":false,"ok":false}}
  [1]
  $ nl check --format json --deterministic measure-gadt.nl
  {"schema":1,"code":"refine/bad-measure","severity":"error","message":"measures over GADT types are not supported in v0","explanation":"A measure must be total and terminating by construction (06 §3): a body that is a single match on its first parameter (a variant, record or list), recursion only on the arm's own pattern variables, and a result sort of int, bool or a declared type.","span":{"file":"measure-gadt.nl","start":290,"end":340,"line":2,"col":37,"end_line":2,"end_col":87,"path":[1]},"fixes":[{"title":"state the fact as a refinement of a function over the GADT instead","applicability":"hint","class":"local","edits":[]}],"related":{"doc":"nl-docs#refine/bad-measure","see":[]},"root_cause_id":"250a10"}
  {"summary":{"errors":1,"warnings":0,"suppressed":0,"trust":{"assumed":0,"nli_refined":0,"partial":0,"unsafe_sendable":0,"audited":0,"lint_allowed":0,"provenance":0},"contracts":{"fns":0,"contracted":0,"refined_types":0},"truncated":false,"ok":false}}
  [1]

A measure over a GADT with a polymorphic index is the same refine/bad-measure, alone (not
type/gadt-not-abstract).

  $ nl check --format json --deterministic measure-gadt-poly.nl
  {"schema":1,"code":"refine/bad-measure","severity":"error","message":"measures over GADT types are not supported in v0","explanation":"A measure must be total and terminating by construction (06 §3): a body that is a single match on its first parameter (a variant, record or list), recursion only on the arm's own pattern variables, and a result sort of int, bool or a declared type.","span":{"file":"measure-gadt-poly.nl","start":124,"end":155,"line":2,"col":34,"end_line":2,"end_col":65,"path":[1]},"fixes":[{"title":"state the fact as a refinement of a function over the GADT instead","applicability":"hint","class":"local","edits":[]}],"related":{"doc":"nl-docs#refine/bad-measure","see":[]},"root_cause_id":"250a10"}
  {"summary":{"errors":1,"warnings":0,"suppressed":0,"trust":{"assumed":0,"nli_refined":0,"partial":0,"unsafe_sendable":0,"audited":0,"lint_allowed":0,"provenance":0},"contracts":{"fns":0,"contracted":0,"refined_types":1},"truncated":false,"ok":false}}
  [1]

A variable written only under a phantom alias in the result (`(ph b)` = int) and in an argument is
existential after expansion (the existential check runs on expanded types).

  $ nl check --format json --deterministic phantom-existential.nl
  {"schema":1,"code":"type/gadt-existential","severity":"error","message":"constructor `P` of `t`: type variable `b` of an argument is not in its result type (t (ph b))","explanation":"v0 GADTs have no existential constructors: every argument type variable is fixed by the result type, so matching never invents a type the arm cannot name.","span":{"file":"phantom-existential.nl","start":36,"end":60,"line":2,"col":19,"end_line":2,"end_col":43,"path":[1,2,1]},"fixes":[{"title":"add `b` to the result type's indices, or give the argument a concrete type","applicability":"hint","class":"local","edits":[]}],"related":{"doc":"nl-docs#type/gadt-existential","see":[]},"root_cause_id":"7192c4"}
  {"schema":1,"code":"lint/phantom-alias","severity":"warning","message":"`x` is unused in an alias, so `(ph a)` and `(ph b)` are the same type; make `ph` abstract in a `sig` to keep the index","explanation":"An alias (type (t p) body) whose parameter p does not occur in body makes (t a) and (t b) the same type, so a phantom index checks nothing; make t abstract in a sig to keep the index. Records, variants and gadts are unaffected. Default on; suppress with (lint-allow phantom-alias \"reason\").","span":{"file":"phantom-existential.nl","start":7,"end":9,"line":1,"col":8,"end_line":1,"end_col":10,"path":[0,1,0]},"fixes":[{"kind":"rewrite_hint","title":"make `ph` abstract in a sig","applicability":"hint","class":"local","edits":[]}],"related":{"doc":"nl-docs#lint/phantom-alias","see":[]},"root_cause_id":"c2febf"}
  {"summary":{"errors":1,"warnings":1,"suppressed":0,"trust":{"assumed":0,"nli_refined":0,"partial":0,"unsafe_sendable":0,"audited":0,"lint_allowed":0,"provenance":0},"contracts":{"fns":0,"contracted":0,"refined_types":0},"truncated":false,"ok":false}}
  [1]

A refined arrow argument whose result names a parameter typed by a constructor variable is open.

  $ nl check --format json --deterministic refine-dep-arrow.nl
  {"schema":1,"code":"refine/unsupported","severity":"error","message":"refined argument `f` of GADT constructor `P` mentions a type variable; v0 refines closed argument types only","explanation":"A signature invariant (06 §7.5) is proved wherever the module produces a value of its type; a sig val that holds the type where no proof reaches (under an arrow, an alias, a non-covariant parameter, a polymorphic instance) is rejected, never silently assumed. The same code rejects a refined GADT constructor argument or dependent arrow whose type mentions the constructor's type variables (06 §7.2): v0 refines closed argument types only.","span":{"file":"refine-dep-arrow.nl","start":19,"end":70,"line":1,"col":20,"end_line":1,"end_col":71,"path":[0,2,1]},"fixes":[{"title":"drop the refinement, or give the argument a type without type variables","applicability":"hint","class":"local","edits":[]}],"related":{"doc":"nl-docs#refine/unsupported","see":[]},"root_cause_id":"8bd8ba"}
  {"summary":{"errors":1,"warnings":0,"suppressed":0,"trust":{"assumed":0,"nli_refined":0,"partial":0,"unsafe_sendable":0,"audited":0,"lint_allowed":0,"provenance":0},"contracts":{"fns":1,"contracted":0,"refined_types":1},"truncated":false,"ok":false}}
  [1]

The three GADT examples (03 §4.4 use cases). `nl sig` lists the GADT as a type item with its constructors
inline and the fns by their arrows; `nl type` at the `n` of `eval`'s `Int` arm shows `a` refined to `int`
in the arm (the node is `int`) while the scrutinee keeps its declared type.

  $ nl sig --deterministic gadt-interp.nl
  {"module":"Gadt_interp","examples":[],"items":[{"name":"expr","kind":"type","type":"(type (expr a) (gadt (Int ((n : int)) (expr int)) (Bool ((b : bool)) (expr bool)) (If ((c : (expr bool)) (t : (expr a)) (e : (expr a))) (expr a)) (Add ((l : (expr int)) (r : (expr int))) (expr int)) (Eq ((l : (expr int)) (r : (expr int))) (expr bool))))","examples":[]},{"name":"eval","kind":"val","type":"(-> (expr a) a)","examples":[]},{"name":"size","kind":"val","type":"(-> (expr a) int)","examples":[]},{"name":"eval-int","kind":"val","type":"(-> (expr int) int)","examples":[]},{"name":"main","kind":"val","type":"(-> Eio.env unit)","examples":[]}]}
  {"summary":{"errors":0,"warnings":0,"suppressed":0,"trust":{"assumed":0,"nli_refined":0,"partial":0,"unsafe_sendable":0,"audited":0,"lint_allowed":0,"provenance":0},"contracts":{"fns":4,"contracted":0,"refined_types":0},"truncated":false,"ok":true}}

  $ nl type --format json --deterministic --node 1,5,2,1 gadt-interp.nl
  {"path":[1,5,2,1],"type":"int","env":[{"name":"n","type":"int"},{"name":"e","type":"(expr a)"}]}
  {"summary":{"errors":0,"warnings":0,"suppressed":0,"trust":{"assumed":0,"nli_refined":0,"partial":0,"unsafe_sendable":0,"audited":0,"lint_allowed":0,"provenance":0},"contracts":{"fns":4,"contracted":0,"refined_types":0},"truncated":false,"ok":true}}

`nl fmt` reaches a fixed point on each example (a second pass changes nothing) and the formatted file still
checks clean.

  $ for f in gadt-interp gadt-vec gadt-state; do chmod u+w $f.nl; nl fmt $f.nl && nl fmt --check $f.nl && nl check --format json --deterministic $f.nl | tail -1; done
  {"summary":{"errors":0,"warnings":0,"suppressed":0,"trust":{"assumed":0,"nli_refined":0,"partial":0,"unsafe_sendable":0,"audited":0,"lint_allowed":0,"provenance":0},"contracts":{"fns":4,"contracted":0,"refined_types":0},"truncated":false,"ok":true}}
  {"summary":{"errors":0,"warnings":0,"suppressed":0,"trust":{"assumed":0,"nli_refined":0,"partial":0,"unsafe_sendable":0,"audited":0,"lint_allowed":0,"provenance":0},"contracts":{"fns":7,"contracted":0,"refined_types":0},"truncated":false,"ok":true}}
  {"summary":{"errors":0,"warnings":0,"suppressed":0,"trust":{"assumed":0,"nli_refined":0,"partial":0,"unsafe_sendable":0,"audited":0,"lint_allowed":0,"provenance":0},"contracts":{"fns":7,"contracted":0,"refined_types":0},"truncated":false,"ok":true}}

The not-abstract message names the index variable as written (`c`).

  $ nl check --format json --deterministic not-abstract-written.nl
  {"schema":1,"code":"type/gadt-not-abstract","severity":"error","message":"matching `Int` refines index `c` of (expr c), which is not locally abstract here","explanation":"A GADT match adds type equations that hold only in its arm, and nl adds them only on the locally abstract type variables of a top-level fn's annotation (03 §4.4), so they cannot leak. A match cannot refine an index that is a concrete or abstract type (a sig-abstract type, a functor parameter's type), a scrutinee of unknown type (annotate it), or a match outside such a fn (a lambda, a letrec, a non-fn val).","span":{"file":"not-abstract-written.nl","start":223,"end":234,"line":8,"col":42,"end_line":8,"end_col":53,"path":[1,5,1,0,2,2]},"fixes":[{"title":"match in a top-level fn annotated with (expr c)","applicability":"hint","class":"local","edits":[]}],"related":{"doc":"nl-docs#type/gadt-not-abstract","see":[]},"root_cause_id":"80d429"}
  {"summary":{"errors":1,"warnings":0,"suppressed":0,"trust":{"assumed":0,"nli_refined":0,"partial":0,"unsafe_sendable":0,"audited":0,"lint_allowed":0,"provenance":0},"contracts":{"fns":0,"contracted":0,"refined_types":0},"truncated":false,"ok":false}}
  [1]

A mismatch whose expected type is the whole context type has no "in T" suffix.

  $ nl check --format json --deterministic mismatch-arm.nl
  {"schema":1,"code":"type/mismatch","severity":"error","message":"expected int, found bool","explanation":"A branch must have the type the context requires; the found type is not it.","span":{"file":"mismatch-arm.nl","start":336,"end":337,"line":10,"col":43,"end_line":10,"end_col":44,"path":[2,5,1,0,1,3,1]},"expected":"int","actual":"a","env":[{"name":"b","type":"bool"},{"name":"x","type":"a"},{"name":"e","type":"(expr a)"}],"fixes":[{"title":"annotate the match, (: (match ..) T)","applicability":"hint","class":"local","edits":[]}],"related":{"doc":"nl-docs#type/mismatch","see":["type/ambiguous"]},"root_cause_id":"d395f8"}
  {"schema":1,"code":"type/mismatch","severity":"error","message":"expected int, found (tuple a' b')","explanation":"A branch must have the type the context requires; the found type is not it.","span":{"file":"mismatch-arm.nl","start":351,"end":352,"line":10,"col":58,"end_line":10,"end_col":59,"path":[2,5,1,0,1,4,1]},"expected":"int","actual":"a","env":[{"name":"x","type":"a"},{"name":"e","type":"(expr a)"}],"fixes":[{"title":"annotate the match, (: (match ..) T)","applicability":"hint","class":"local","edits":[]}],"related":{"doc":"nl-docs#type/mismatch","see":["type/ambiguous"]},"root_cause_id":"ee5c53"}
  {"schema":1,"code":"type/mismatch","severity":"error","message":"expected a, found int (the equation a = int ends with its arm)","explanation":"A branch must have the type the context requires; the found type is not it.","span":{"file":"mismatch-arm.nl","start":357,"end":358,"line":10,"col":64,"end_line":10,"end_col":65,"path":[2,5,2]},"secondary":[{"span":{"file":"mismatch-arm.nl","start":292,"end":293,"line":9,"col":34,"end_line":9,"end_col":35,"path":[2,4]},"label":"return type a declared here"}],"expected":"a","actual":"int","env":[{"name":"r","type":"int"},{"name":"x","type":"a"},{"name":"e","type":"(expr a)"}],"fixes":[{"title":"annotate or change the expression to a","applicability":"hint","class":"local","edits":[]}],"related":{"doc":"nl-docs#type/mismatch","see":["type/ambiguous"]},"root_cause_id":"37885d"}
  {"summary":{"errors":3,"warnings":0,"suppressed":0,"trust":{"assumed":0,"nli_refined":0,"partial":0,"unsafe_sendable":0,"audited":0,"lint_allowed":0,"provenance":0},"contracts":{"fns":0,"contracted":0,"refined_types":0},"truncated":false,"ok":false}}
  [1]

A guarded or-pattern keeps no equations: a body that needs the alternatives'
common equation is a type/mismatch.

  $ nl check --format json --deterministic guarded-or-equation.nl
  {"schema":1,"code":"type/mismatch","severity":"error","message":"expected int, found a","explanation":"A branch must have the type the context requires; the found type is not it.","span":{"file":"guarded-or-equation.nl","start":228,"end":229,"line":5,"col":63,"end_line":5,"end_col":64,"path":[1,5,2,2,1]},"expected":"int","actual":"a","env":[{"name":"n","type":"int"},{"name":"x","type":"a"},{"name":"p","type":"(tuple (e2 a) (e2 a))"}],"fixes":[{"title":"annotate or change the expression to int","applicability":"hint","class":"local","edits":[]}],"related":{"doc":"nl-docs#type/mismatch","see":["type/ambiguous"]},"root_cause_id":"002b2a"}
  {"summary":{"errors":1,"warnings":0,"suppressed":0,"trust":{"assumed":0,"nli_refined":0,"partial":0,"unsafe_sendable":0,"audited":0,"lint_allowed":0,"provenance":0},"contracts":{"fns":0,"contracted":0,"refined_types":0},"truncated":false,"ok":false}}
  [1]
