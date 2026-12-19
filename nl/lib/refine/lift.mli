(** Measure lifting (spec 06 §3.1-§3.3): constructor equations, match
    hypotheses, automatic measures ([is-C], non-negativity), record field equations, transparent
    record measures, and the predicate scope ({!Pred.scope}) that names them.

    {b Measures.} Each measure is an uninterpreted symbol, named by its canonical name: the module
    path and name joined with [.] ([size], [Conn.quota]); {!Logic.to_smt} instantiates it per argument
    sort ([size%tree<int>]). The prelude measures are [len] (every [list<σ>]), [alen] ([array<σ>],
    [iarray<σ>]) and [slen] ([string]); [len] has the equations of its definition
    [(match l ([] 0) ((:: _ t) (+ 1 (len t))))], [alen]/[slen] have no constructor equations (arrays and
    strings are built by prelude functions whose refined signatures carry the facts). All three are
    non-negative. A user measure applies at a sort when its parameter type matches it ([sum-of] over
    [(list int)] does not apply at [list<bool>]).

    {b Arm bodies as terms.} One grammar: a measure arm body (typed program code) is quoted back to its
    surface s-expression and parsed by {!Pred.parse} as [(= %res body)] in the scope of {!scope}
    whose binders are the arm's pattern variables, at the sorts of the instance being lifted, plus
    [%res] at the measure's result sort; [%res] and the pattern variables are then substituted.
    Names resolve by binding ({!Measure.binding}), not spelling: a bare variable must be a pattern
    variable, the parameter (the matched value) or a logic constant no local shadows; an application
    head a declared measure or a prelude grammar function. An arm body outside the predicate grammar
    (a constructor value, a string literal, a program call, a call of a function-valued local) is
    refine/bad-measure ({!validate}); were one to reach lifting it would give no equation for that
    constructor and make the measure not non-negative.

    {b Which arm.} For a constructor [C], the arms are scanned in order: an arm whose pattern cannot
    match [C] is skipped; the first arm that matches every [C] value (top pattern [C], [::], [[]],
    [_], a variable, an [as] or an or-pattern alternative, with variables or [_] for the arguments)
    and has no guard gives the equation; a refutable or guarded arm that may match [C] first means no
    equation (sound: nothing is assumed). *)

type env

val make : measures:string list list -> ?quants:(string * Pred.quant) list -> Tast.file -> env
(** [measures]: the qualified names declared as measures (as refine.ml's [measure_names] collects
    them); every typed fn of such a name (a [TMeasure], or a [TFn] in a mutually recursive group),
    module and functor bodies included.
    Computes non-negativity once.

    [quants]: the generated measures of the quantifier sugar, named and
    in numbering order ({!Vc.quant_numbering}); registered before anything is parsed, so every
    constructor and match site sees them. *)

(** {b Generated measures}. The scope's {!Pred.scope.quant} lowers a
    quantifier to its measure: the one registered under its key, else a new one named
    [%forall_N] / [%exists_N] / [%sum_N] (N the next number of its kind). A generated measure is an
    ordinary measure over [list<T>] with 0 or more extra parameters, arms
    [([] true) ((:: %x %t) (and p (%forall_N %t %k1 ..)))] ([false]/[or] for exists, [0]/[+] for
    sum), so {!ctor_eqs} (no parameter) and {!arm_eq} / {!Measax} (parameters) unfold it like a
    declared one; a sum is non-negative by the rule of {!param_nonneg} / {!auto_measures}. It has no
    spelling in {!scope}: not callable, not listed, never emitted. *)

val occurrences : env -> Pred.quant list
(** Every quantifier lowered so far, in lowering order (repeats included). *)

val quantifiers : env -> (string * Sexp.t) list
(** The generated measures in numbering order: name and the sugar as written (at the occurrence
    that numbered it). *)

val sugar : env -> Logic.prop -> Logic.prop
(** Every application of a generated measure as the sugar it came from, for display only: a
    nullary pseudo-measure named [forall ((x : T)) l p] (the binder and type as written, [l] and the
    parameters the actual terms), so the printers show [(forall ((x : T)) l p)]. *)

val sugar_t : env -> Logic.term -> Logic.term

val ctor_eqs : env -> ctor:string -> result_sort:Logic.sort -> v:Logic.term -> args:Logic.term list -> Logic.prop list
(** The strengthened result of [(C e1 .. en) : {v : T | ..}] (06 §3.1): for every measure that applies
    at [result_sort], in order (prelude [len], [alen], [slen], then the file's measures in
    declaration order), its equation instantiated with [v] and the argument terms
    ([(:: h t)] → [(= (len v) (+ 1 (len t)))], [[]] → [(= (len v) 0)]); then, for a variant other than
    [list], [(is-C v)] and [(not (is-D v))] for every other constructor [D] in declaration order.
    [ctor] may be qualified ([Conn.Opened]); only its last segment is used, the sort names the type.
    Wrong arity or an unknown constructor: [[]]. *)

val match_hyps : env -> scrutinee:Logic.term -> sort:Logic.sort -> ctor:string -> args:Logic.term list -> Logic.prop list
(** The hypotheses of the arm [(C x1 .. xn)] of a [match] on [scrutinee] (06 §3.1): {!ctor_eqs} with
    [v = scrutinee] and the pattern variables' terms as arguments (the same equations, [is-C] and the
    negative [is-D] facts). *)

val param_arity : env -> string list -> int
(** [param_arity env q]: the number of extra parameters of the measure with qualified path [q]
    ([(measure all_le ((l : (list int)) (k : int)) ..)] has 1); 0 for an
    unparametric measure, a prelude measure or an unknown name. *)

val arm_eq :
  env -> measure:string list -> ctor:string -> sort:Logic.sort -> v:Logic.term -> args:Logic.term list -> extra:Logic.term list -> Logic.prop option
(** [arm_eq env ~measure ~ctor ~sort ~v ~args ~extra]: the arm equation of the measure with qualified
    path [measure] for constructor [ctor] (last segment used) at the value [v] of sort [sort], its
    arguments [args] and the extra arguments [extra] substituted for the extra parameters:
    [all_le], [::], [v], [h t], [b] gives [(<=> (all_le v b) (and (<= h b) (all_le t b)))]. With
    [extra = []] for an unparametric measure it is that measure's {!ctor_eqs} equation. [None] when the
    arm is refutable or guarded (as for {!ctor_eqs}), the measure does not apply at [sort], or an
    arity is wrong.

    {b Parametric measures} (n >= 1 extra parameters) have no equation in {!ctor_eqs} or
    {!match_hyps} (the extra arguments are not known at the site), no {!auto_measures} fact and no
    {!transparent_eqs} equation; their solver symbol is [m%s,s1,..,sn] of arity 1+n
    ({!Logic.to_smt}). *)

val auto_measures : env -> Logic.term -> Logic.sort -> Logic.prop list
(** The automatic facts at a binder [x] of sort [s] (06 §3.2): [(>= (m x) 0)] for every non-negative
    [int] measure that applies at [s], in the order of {!ctor_eqs}.

    Non-negativity: a measure is non-negative iff every arm body is a sum of
    non-negative parts, where a part is an integer literal [>= 0] or an application of a non-negative
    measure ([len], [alen], [slen], or a user measure — the one being defined included: recursion is
    structural, so this is well-founded induction). This covers [(+ 1 (m t))], [(+ (m a) (m b))]
    and any nesting of [+], e.g. [(+ 1 (+ (size l) (size r)))]. Mutually dependent
    measures are solved as a greatest fixpoint. Guards are ignored (every arm body counts). *)

val transparent_eqs : env -> Logic.term -> Logic.sort -> Logic.prop list
(** Transparent record measures: for every measure that applies at [s] whose body is a
    single unguarded arm with a record pattern and which does not apply itself, the hypothesis
    [(= (m x) <arm body with each field variable f as (. x f)>)] ([(<=> ..)] for a [bool] measure),
    e.g. Example 6's [(= (Conn.quota c) (. c left))]. (A measure reading a mutable field is refine/bad-measure, {!Measure.validate}.) *)

val param_nonneg : env -> string -> bool
(** [param_nonneg env m]: [m] (a canonical name) is a parametric [int] measure that is non-negative
    whatever its extra arguments: every arm body is a sum or product
    ([mul] products, a literal factor [>= 0]) of non-negative literals and non-negative measure
    applications; a part mentioning an extra parameter is not non-negative. Its fact
    [(>= (m v k..) 0)] is emitted per application by {!Measax}, never at a binder. *)

val transparent_app : env -> measure:string -> sort:Logic.sort -> v:Logic.term -> extra:Logic.term list -> Logic.prop option
(** The {!transparent_eqs} equation of the parametric measure [measure] (a canonical name) at the
    application [(measure v extra..)], [v] of record sort [sort]: [(= (m v k..) body)] with each field
    variable as [(. v f)] and the extra parameters as [extra]; [None] for an unparametric or
    non-transparent measure. Emitted per application by {!Measax}. *)

val record_construct : env -> v:Logic.term -> sort:Logic.sort -> (string * Logic.term) list -> Logic.prop list
(** Construction [{f1 e1 .. fn en} : {v : R | ..}] (06 §3.3): [(= (. v fi) ei)] for every immutable,
    non-[float] field, in declaration order ([(<=> (. v f) e)] for a [bool] field). Mutable fields never
    (06 §7.6). Unknown record sort: [[]]. *)

val record_update : env -> v:Logic.term -> r:Logic.term -> sort:Logic.sort -> (string * Logic.term) list -> Logic.prop list
(** Update [{r with f e ..} : {v : R | ..}] (06 §3.3): [(= (. v f) e)] for every updated field and
    [(= (. v g) (. r g))] for every other field [g], immutable non-[float] fields only, in declaration
    order. *)

val resolved : string list -> string
(** [resolved q]: the spelling, in predicates, of a name Infer resolved to the top-level item [q]
    ({!Tast.Var}'s [def], {!Tast.file.pnames}): [%] then the canonical name ([%Conn.quota]); no
    written name can take it, and {!scope} always has it. *)

val scope : env -> mp:string list -> binders:(string * Logic.sort) list -> Pred.scope
(** The predicate scope at module path [mp] (the module a predicate is written in): the given
    [binders]; the logic constants (an [int] [val] whose body is an integer literal) visible from [mp];
    the measures visible from [mp] as written (unqualified within their module and its submodules,
    qualified otherwise; the innermost enclosing declaration wins, like value lookup), the prelude
    measures, and [is-C] for every constructor of a variant type; record fields of every known record
    sort. [preds] is empty: the caller adds the file's inline predicates.

    Every measure and constant is also listed under its {!resolved} spelling.

    [canon] maps a measure as written to its canonical name ([quota] → [Conn.quota] at
    [mp = ["Conn"]]), so {!Pred.parse} yields solver symbols directly. [List.length],
    [Array.length], [String.length] are listed under their own spelling and always name the prelude
    measures, even inside a module that declares its own [len]. *)

val validate : measures:string list list -> Tast.file -> Diag.t list
(** 06 §3 condition 3: every arm body (and guard) of every measure is a term of the
    predicate grammar ({!Pred.parse}) over the arm's pattern variables and the parameter: a divisor
    or factor is a nonzero literal or logic constant, no program call, no [let]. A violation is
    [refine/bad-measure] at the arm body. Run after {!Measure.validate} found nothing. *)

val unpercent : string -> string
(** The text with every [%] removed: a {!resolved} spelling reads as written (no nl name holds [%]). *)
