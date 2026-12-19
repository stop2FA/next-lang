(** Constraint generation (spec 06 §4.4-§7): one top-level [fn] at a time, its
    callees seen only through their signatures, its body walked into proof obligations
    [hyps ⊢ goal] in QF_UFLIA. Nothing is solved here ({!Refine} does that).

    {b Values.} The walk is in A-normal form: every program value that is not itself a term of the
    logic (a call result, a constructor, a record, a program-level [+ - neg *], a measure called from
    code) gets a binder: the [let] name it is bound to, else a fresh [%k] (nl identifiers never
    contain [%]). Every binder carries the implicit facts of 06 §2.2/§3.2 ([(in_range x)] for an
    [int], [(in_range (len x))] for the prelude length measures, the non-negativity of
    {!Lift.auto_measures}, and {!Lift.transparent_eqs} of the measures declared in the current module
    or an enclosing one) and its own refinement (its {!binder.refinement}).

    {b Hypotheses} come from: parameter refinements (aliases expanded) and [requires]; path
    conditions of [if] and of short-circuit [and]/[or] (in [(and a b)], [a] holds while [b] is
    evaluated; in [(or a b)], [(not a)]); facts produced inside a branch are kept after it guarded by
    the branch condition ([(=> c fact)]); constructor equations, [is-C] and refined constructor
    arguments at [match] arms ({!Lift.match_hyps}); match guards; selfification [(= x e)] of a [let]
    whose initialiser is a term; callee postconditions (result refinement and [ensures] of the
    callee's signature, arguments substituted); guarded arithmetic results ({!Logic.guarded_arith});
    record construction/update equations ({!Lift.record_construct}, {!Lift.record_update}); refined
    record fields at every immutable field access; [assert]ed and [assume]d predicates; [false] after
    an [(unreachable)] or a [(todo)] (neither returns). *)

type source = Declared | Inferred | Callee of string  (** 06 §10 [env[].source] *)

type binder = {
  name : string;  (** the logic name ([x], [x%2] when a [let] shadows [x], [%3] for an intermediate value) *)
  shown : string;  (** as written ([%k] for an intermediate value) *)
  ty : string;  (** the program type, as {!Ty.to_string} prints it *)
  sort : Logic.sort;
  refinement : Logic.prop;  (** the facts introduced with the binder, implicit facts excluded *)
  source : source;
  span : Loc.span option;
  user : bool;  (** a parameter or a local of the program (not an intermediate value) *)
}

(** A constructor fact: [cf_v] is the value [(cf_ctor cf_args ..)] of sort
    [cf_sort]. Recorded beside the hypotheses (not a hypothesis, never sent to the solver nor
    serialised) at a constructor application ({!Lift.ctor_eqs}'s site; [cf_ctor] is its last
    segment), at each cell of a list literal (the [[]] and every [::]), at a [match] arm's
    constructor pattern ([cf_v] the scrutinee, [cf_args] the pattern variables' terms) and, for a
    later arm after an unguarded [(:: x y)] arm of variables and wildcards, [[]] of the scrutinee. The
    parametric-measure instances (Measax) unfold measures through them. *)
type ctor_fact = { cf_v : Logic.term; cf_ctor : string; cf_sort : Logic.sort; cf_args : Logic.term list }

type obligation = {
  origin : string;
      (** which rule produced it: ["precondition of argument N of F"] (F as written: [/], [Array.get!],
          [f]), ["precondition of `f`"] (its [requires]), ["postcondition of `f`"], ["field `x` of T"],
          ["argument N of constructor C"], ["write to `r`"], ["assert"], ["unreachable arm"],
          ["decreases at the call to `f`"] (twice per call: [(<= 0 e')], then [(< e' e)]) *)
  span : Loc.span;
  path : int list;
  hyps : Logic.prop list;  (** in generation order *)
  goal : Logic.prop;
  code : string;  (** [refine/precondition|postcondition|violated|unreachable|decreases] *)
  env_excerpt : binder list;  (** the program binders in scope, in declaration order *)
  decls : Logic.decls;  (** the sort of every binder the obligation may mention *)
  expected : string option;  (** the refined type to establish, as written (["{d : int | (<> d 0)}"]) *)
  actual : string option;  (** what is known of the value, when it is a binder (["{n : int | (= n (len xs))}"]) *)
  abinder : binder option;  (** that binder (its refinement may hold κ applications until {!Liquid.apply}) *)
  budget : int option;  (** the function's [(budget n)] *)
  defs : (string * Logic.term) list;  (** an intermediate value [%k] -> its defining term, when it has one *)
  srcs : (string * Loc.span) list;  (** an intermediate value [%k] -> the span of its expression *)
  names : (string * string) list;
      (** a binder -> its name as written, when it has one (a shadowed [x%2] -> [x]; a lazily bound
          local; a fresh argument -> its parameter) *)
  site : Loc.span * int list;  (** the node whose precondition this is (the call, the division), else [span, path] *)
  cfacts : ctor_fact list;  (** the constructor facts in scope, in generation order; internal, never serialised *)
}

(** A template of the candidate set Q (06 §4.3): a predicate over [tvars] (all its free binders, with
    their sorts), instantiated by putting the refined value or an in-scope binder of the same sort
    for each; [tvalue], when given, is the variable the refined value must take (a refinement's own
    binder, a qualifier's first parameter); otherwise the value must take at least one. *)
type template = { tprop : Logic.prop; tvars : (string * Logic.sort) list; tvalue : string option }

(** A Horn clause [chyps ⇒ κ(chead)]: [chead] gives the value and the formals' arguments; [None]
    means a value nothing is known of flows into κ (an escaping lambda's argument). *)
type kclause = { chyps : Logic.prop list; chead : Logic.term list option; cfacts : ctor_fact list }
(** [cfacts]: the constructor facts of the clause's context, in generation order ([[]] for an
    unknown clause). *)

(** A κ-variable (06 §4.3, Liquid Types): an unknown refinement of [kbinder] (the value [v]) and of
    the [kformals], placed at
    - a [match] join point with several arms (each arm's value is a clause), the [let] name when the
      match is a [let] initialiser;
    - each parameter of a lambda (fed by the direct calls of a [let]-bound lambda; any other use of
      the lambda is an escape, an unknown argument) and its result, over [v] and the parameters
      (fed by its body; a direct call's result gets the κ with the arguments substituted);
    - the result of a call whose written result type is a type variable of the callee (fed by the
      arguments written with exactly that type variable; one inside another argument type is
      unknown).
    [letrec] functions get none (06 §4.1). The κ appears in hypotheses as {!kapp}; {!Liquid} solves
    the κs and replaces them. [kscope] is the program binders in scope at the site (declaration
    order); [kmeasures] the measures applicable at [ksort] with their result sorts; [ktemplates] the
    signature atoms and qualifiers. A κ nothing flows into gets one unknown clause. *)
type kconstraint = {
  kvar : string;  (** [κ1], [κ2], ... per function, in creation order *)
  kbinder : string;
  ksort : Logic.sort;
  kformals : (string * Logic.sort) list;
  khyps : Logic.prop list;  (** the hypotheses at the site *)
  ksite : Loc.span * int list;
  kscope : (string * Logic.sort) list;
  kmeasures : (string * Logic.sort) list;
  ktemplates : template list;
  kclauses : kclause list;
  kdecls : Logic.decls;
}

val kapp : string -> Logic.term list -> Logic.prop
(** [kapp "κ1" (v :: args)]: the application of κ1 to the value and its formals' arguments (a
    pseudo-measure [%κ1], never sent to the solver). *)

val kapp_view : Logic.prop -> (string * Logic.term list) option

type ctx

val make : measures:string list list -> ?quants:(string * Pred.quant) list -> Tast.file -> ctx
(** File-wide tables: {!Lift.make} (with the numbered generated measures [quants]), the file's type
    declarations (refined aliases, constructor argument and field types, as written), every top-level
    fn's signature, the inline preds. *)

val quant_numbering : ctx -> Tast.file -> (string * Pred.quant) list
(** The numbering of the generated measures from a walk of the file with [ctx] (every unit checked): each
    key once, at its first occurrence in source order, signatures first (the file sig, named sigs, the
    sig vals and invariants of modules, functors and functor parameters), then everything else, then
    occurrences with no position; ties by key. Per kind the names are [%forall_1], [%forall_2], ... in
    that order. [[]] when the walk lowered no quantifier. A second {!make} with these [quants] checks the
    file with names that depend on the source only, never on the walk order. *)

val read_facts : ctx -> decls:Logic.decls -> known:Logic.prop list -> Logic.prop list -> Logic.prop list
(** [read_facts ctx ~decls ~known props]: the facts of every immutable field read in [props] that
    does not occur in [known] (in_range, measure non-negativity, the field's declared refinement), as
    an obligation's own reads get them; facts already in [known] or [props] are left out. For the field reads
    {!Measax} instances introduce. *)

val lift : ctx -> Lift.env

val abstract : ctx -> string list
(** The canonical names of the measures a signature declares (abstract outside their module). *)

val check_fn : ctx -> ?mp:string list -> ?group:Tast.fn list -> Tast.fn -> obligation list * kconstraint list
(** The obligations of one fn written in module [mp] (default [[]]), in generation order. [group] is
    its recursive group ([TFn] members, default [[fn]]): a call to a member with a [(decreases e)]
    of its own is a recursive call site (found with {!Total.calls}). *)

val check_val : ctx -> ?mp:string list -> name:string -> Ast.ty -> Tast.expr -> obligation list * kconstraint list
(** A top-level [val] (or a test body, with an unrefined type): its body against its written type. *)

val check_property : ctx -> ?mp:string list -> name:string -> (string * Tast.expr) list -> Tast.expr -> obligation list * kconstraint list
(** A [(property ..)] body, like a test body: each argument an unknown value of its generator's
    element type (one binder per argument), the generator expressions walked too. *)

val check_file_sig : ctx -> Tast.file -> obligation list
(** The file's refined first-form [sig] against the file, per val, like a module's (06 §7.5). *)

val errors : ctx -> Diag.t list
(** The [refine/bad-pred] errors met so far (a refinement, contract or assert outside the grammar);
    such a predicate is neither assumed nor checked. Deduplicated, in the order met. *)

(** {b Refined prelude items.} A call to a prelude value whose [.nli] type is refined (06 §4.1 item
    4: [List.length], [Array.length], [Array.get!], [Array.set!], [String.length],
    [String.to_list], [Char.code]; {!Env.refined_prelude}) goes through that type as its signature:
    its argument refinements are preconditions, its result refinement a postcondition, trusted. [/]
    and [mod] are operators, built in: [(d : {d : int | (<> d 0)})]. *)

type probe = {
  ptarget : int list;
  mutable phit : binder option;
  mutable pks : kconstraint list option;
  mutable pdefs : (string * Logic.term) list;
  mutable psrcs : (string * Loc.span) list;
  mutable pnames : (string * string) list;
}
(** [nl type --node] (10 §3): the binder a local variable at the source path [ptarget] denotes, as the
    walk first meets it ([phit]), and, once the walk of the function it was met in is done, that
    function's κs ([pks]) and its intermediate values' defining terms and source spans ([pdefs],
    [psrcs], as {!obligation.defs} and {!obligation.srcs}). *)

val probe : probe option ref

val show : Logic.prop -> string
(** {!Logic.to_surface}. *)

val actual_text : binder -> string
(** [{x : T | p}], or [T] when [p] is [true] (an obligation's [actual]). *)

(** {2 Signatures (06 §7.5)}

    A [sig] (inline or named) of a module or functor shows its clients only the types it declares:
    a call from outside the module goes through the signature's val type (its arrow, refinements
    intact, no [requires]/[ensures]), a use of a non-arrow val has the signature's type. A functor
    body sees its parameter through the parameter's signature; clients of an application
    [(module N (F A))] see F's result signature (else F's body's types, written in F). Names
    are never re-resolved: a program name is its {!Tast.Var} [def], a written predicate's identifier
    its {!Tast.file.pnames} entry (Infer's positional resolution, opens included), spelled
    {!Lift.resolved}.

    An abstract measure (a signature's bodiless [measure]) is uninterpreted outside its module: no
    transparent equation, no constructor equation, no non-negativity from its definition.

    A signature invariant [(invariant ((x : T)) p)] (T ground) is a refinement of T wherever T
    occurs in a shown val's type, through covariant positions: inside the module it is proved
    ([refine/violated], origin ["invariant on `T`"], T as written in the signature) of the result of
    every shown fn and val and of the arguments of a call to a shown fn from inside the module, and
    assumed of the parameters of shown fns; it is assumed of every binder of sort T outside the
    module. T at a position no proof reaches (under an arrow, through an alias, under a parameter
    that is not covariant, a polymorphic instance of T's constructor) is the error
    [refine/unsupported] on the sig val ({!check_sig}). *)

val check_sig : ctx -> ?mp:string list -> Tast.top -> obligation list
(** The boundary obligations of a [TModule]/[TFunctor] with a signature written in module [mp]
    (default [[]]), or of a functor application [TModuleApp]; [[]] for any other top. Per val of the
    signature, refined subtyping (06 §7.4) of the definition's type against the val's type
    ([refine/violated]): the signature's parameter refinements, [requires] and the module's
    invariants are hypotheses and the definition's parameter refinements and [requires] goals
    (contravariance); the definition's result refinement and [ensures] are hypotheses and the
    signature's goals (covariance); refinements inside the types likewise; named arguments are the
    definition's parameter names on both sides. Origins: ["signature of `M.f`"] (module or functor
    body against its signature, at the definition), ["argument `A` of functor `F`"] (each val of
    F's parameter signature, read in A, against what A shows, at the application). *)

val check_nli : ctx -> Tast.file -> unit
(** The refinement predicates of the file's imported [.nli] vals ({!Tast.file.nli_refined}), each
    parsed once whether or not the item is used: one outside the grammar is a [refine/bad-pred]
    error at its span in the [.nli] file ({!errors}; a use reports nothing further). *)

val gadt_decl_checks : ctx -> Tast.file -> unit
(** The GADT declarations of the file (06 §7.2): a refined constructor argument whose refined type
    mentions a type variable (or, in an arrow argument, a refinement that may name an earlier
    parameter whose type mentions one) is [refine/unsupported] at the constructor. *)

(** Helpers Measax shares. [is_prefix a b]: [a] is a prefix of [b];
    [measure_module m]: the module path of the dotted measure name [m]; [measures_of p]: the
    measures [p] applies (κ pseudo-measures and [is-C] included, repeats kept). *)
val is_prefix : string list -> string list -> bool
val measure_module : string -> string list
val measures_of : Logic.prop -> string list
