(** Capture analysis, group modes and the moded type of every expression (spec 07 §5, §5.1, §8, §9).

    {b Scope.} The pass keeps its own lexical scope of [Tast] binders: fn parameters, lambda
    parameters, [let]/[let?] patterns (sequential), [letrec] names and parameters, match patterns,
    property generators, and [parallel] names, which are bound in the body only (the pool and the
    branches see the outer scope). A binder spelled like an outer one shadows it: identity is the
    binder, never the [ml] spelling.

    {b [m(y)] / Mty of a [Var]} (instantiated at the occurrence type by [Mty.bind]):
    - a fn parameter: [Mty.of_written] of the fn's written arrow, parameter i;
    - a [let]-bound [PVar]: its initialiser's Mty (structural for tuple, constructor, record and
      list literals, the computed mode for a lambda, partial application or alias); an alias of a
      top-level or .nli value keeps that value's scheme ([(sendable a)] flags intact, instantiated at
      each occurrence), so [(let ((mk Atomic.make)) (mk (ref 0)))] keeps the demand;
    - a [PVar] bound directly to [(unsafe_sendable e _)] is assumed (07 §9), and the assumption
      lives ONLY in its capture grade ([captures]: [Sendable]) and in its grade as an argument of a
      partial application (a closure over its arguments, 07 §5.1). Its Mty, and so every other use
      ([do]/[if]/[tuple], a full-application argument, an alias [(let ((z y)) ..)]), is [e]'s
      ordinary Mty; to pass it where sendable is demanded, write [(unsafe_sendable y "r")] there;
    - a [let] or [match] pattern binder: its projection of the scrutinee's Mty (a tuple, list or
      option component; a constructor payload or record field of a user type at its written type,
      instantiated from the scrutinee's arguments with flags kept), computed lazily; [plain] where
      the shapes do not allow it, for a row tag and an or-pattern;
    - a lambda or [let?] binder: [plain] of its type; a lambda parameter's [(sendable T)]
      annotation grants nothing;
    - a [parallel] name: its branch's Mty;
    - a [letrec] member: an n-ary arrow over its parameters' [plain] types with the group mode;
    - a top-level fn: [of_written] of its written n-ary arrow with its group mode; a top-level
      [val]: its written Mty, with the initialiser's mode at the top arrow when the written type
      is a plain arrow;
    - a sig val used outside its module: its declared Mty (a plain arrow is [Local], 07 §5), the
      signature's types requalified to the module's paths ([Mty.requalify]); inside, the
      implementation's;
    - a functor parameter's sig val in the functor body: its declared Mty, the signature's types at
      the parameter's paths ([param_path]); Send checks each application's argument against it;
    - a prelude val: [Sendable] at the top arrow, except module [Eio] (the [Var.path] head, or the
      item's prelude module) and [(effect ambient)] items, which are [Local]; an imported [.nli] val:
      [Local] unless [sendable (audit ..)];
    - anything else (a functor application's value): [plain].

    {b Written types} are zipped with the file's written aliases ([expand], [Mty.expander]), so an
    alias of an n-ary arrow keeps its arity.

    {b Annotations}: an expression annotated [(: e (sendable T))] ([Tast.file.annots]) has [T]'s
    written Mty: it is assumed (07 §2.3), after Send checks [e] against it ([mty_unassumed]). Any
    other annotation leaves the computed Mty.

    {b [mty] of other forms}: a lambda by its captures; an application with fewer
    arguments than the callee's arity is the callee's remaining parameters with mode
    [mode(f) ⊔ g(e1) ⊔ .. ⊔ g(ek)] (07 §5.1); a saturated call is the callee's written result,
    instantiated from the arguments' Mtys and then the occurrence type; [if]/[match] join their
    branches, list literals their elements ([Mty.join]); [let]/[let?]/[letrec]/[parallel]/[do] are
    their body (last form); tuple, constructor and record literals are structural; field access the
    field's written type instantiated; [ref]/[deref] structural; [(unsafe_sendable e _)] is [e]'s
    Mty with a [Sendable] top arrow; everything else [plain].

    {b Instantiation from several sources.} At a call, a constructor literal, a record literal or
    update, and a field access, a type variable can be bound by several arguments, payloads or
    fields; their bindings are joined ([Mty.join]), never first-wins, so [(pick s g)] with
    [pick : (-> a a a)] is local when [g] is. A variable whose bindings have no join (an invariant
    argument or an arity they disagree on) is a conflict recorded at that expression ([conflicts]:
    "the arguments instantiate `a` with incompatible modes"), and the variable falls back to the
    instance type ([plain]). Falling back silently would drop parameter demands:
    [(pick (Par.spawn pool) f2)] with incompatible arities could then accept a local closure.

    {b Rigid variables} ([rigid]): in a top-level fn's body, the variables of its written type
    without [(sendable a)]; in a top-level val's body, likewise for the val's written type; none
    in tests and properties. In addition, inside a generalised [let] initialiser or [letrec]
    member body, the type variables its binding generalises ([Tast.file.let_gen], recorded by
    Infer, found by node identity; two entries for one node with different variables are an internal
    error), exactly like a top-level fn's scheme variables: a caller may instantiate them with
    anything, so [(let ((mk (lambda (x) (Atomic.make x)))) ..)] is G-Var local at [(Atomic.make x)].
    A let alias of a top-level or .nli value, or of such an alias (any chain length), keeps the
    aliased scheme (kind [KScheme]), so its flags are never lost.

    {b Groups} (07 §5.1): each [TFn] group (one SCC) and each [letrec] group starts every member
    [Sendable] and raises it to [Local] on a local free variable, directly or through another member,
    until stable. A group reached while it is being solved reads its members' current modes. *)

type witness = Free of string * string | Via of string list
(** a local free variable and its type | the top-level value (def path) it was reached through *)

type tmode = { mode : Mty.mode; witness : witness option }

type ctx

val make : Grade.env -> Tast.file -> ctx
(** Top-level groups are solved on first demand ([top_mode], [mty], [captures], [iter]). *)

val top_mode : ctx -> string list -> tmode
(** By def path (module path @ name). A top-level fn's group mode, a val's top-arrow mode (a
    non-arrow val: its grade). The witness is the first local free variable in source order:
    [Via p] when it is a top-level user value whose arrow is local, else [Free (name, type)]. An
    unknown path is [Local] with no witness. *)

val chain : ctx -> string list -> string * (Loc.span * int list) list
(** "`f` is local: it mentions `g`, which mentions `cache : (Hashtbl.t string int)`" (cut by
    [Diag.normalise_message]) and one site per link: the occurrence, inside each member, of the
    next. "`f` is sendable" with no sites when it is. *)

val impl_mty : ctx -> string list -> Mty.t option
(** By def path, a top-level user fn's or val's moded type as its own module sees it: a fn's
    written n-ary arrow with its group mode, a val's written Mty with its top-arrow mode ([None]
    for anything else). Send's site 6. *)

val sig_mty : ctx -> inside:string list -> into:string list -> Tast.sig_item list -> Ast.ty -> Ty.scheme -> Mty.t
(** A sig val's declared Mty: [Mty.of_written] of its written type (aliases seen from [inside]),
    the types the signature [items] declares requalified to [into] ([Mty.requalify]); a plain
    arrow is [Local]. *)

val param_path : string list -> string -> string list
(** The module path of functor [F]'s parameter [X]'s types: [["$param"; "F"; "X"]]. *)

type scope

val inside : scope -> string list
(** the module path the scope's code is in (Grade's [~inside]) *)

val rigid : scope -> int list
(** the enclosing top-level fn's scheme variables without [(sendable a)], and those of every
    enclosing generalised let or letrec binding (Grade's [~rigid]) *)

val flagged : scope -> int list
(** The locally abstract constants (ids) the enclosing GADT-matching fn writes [(sendable a)]:
    Grade's [~flagged], so they are sendable wherever the body meets them. *)

type capture = {
  name : string;
      (** as written: a local's nl name (a macro mark suffix [__n] dropped only when the binder atom
          shows the name was marked, so a user's [x__1] stays), a top-level's def path, an .nli
          item's qualified name *)
  ty : string;  (** the type at the first occurrence *)
  first : Loc.span * int list;
  binder : (Loc.span * int list) option;  (** a local's binder atom, a top-level user value's definition *)
  grade : Grade.grade;
}

val captures : ctx -> scope -> Tast.expr -> capture list
(** The free variables of [e] (relative to [scope]: names bound inside [e] are not free) with their
    grades, in source order of first occurrence, one entry per binding. Top-level, prelude and
    imported values are included. The operand of an [Unsafe] node contributes nothing (07 §9). An
    assumed binder's grade is [Sendable]. *)

val mty : ctx -> scope -> Tast.expr -> Mty.t

val conflicts : ctx -> (Loc.span * int list * Mty.failure * string) list
(** Joins with no bound ([Mty.join]'s [Error]), with a message, in the order [mty] met them:
    - an [if]/[match] branch or list element whose Mty disagrees with the earlier ones on an invariant
      argument or arity: the offending branch's span and path, once per branch ("the branches of this
      expression instantiate T with incompatible modes"); there, [mty] keeps the first branch's Mty;
    - a type variable bound by several arguments, payloads or fields with no join: the call's,
      literal's or update's span and path, once per variable ("the arguments instantiate `a` with
      incompatible modes", [a] named as [Mty.to_string] names the callee's scheme, or by the type
      declaration's parameter position); there, the variable is [plain].
    Send reports them as [send/mode-mismatch]. *)

val iter : ctx -> Tast.file -> (scope -> Tast.expr -> unit) -> unit
(** Every expression of every root (fn and measure bodies, vals, tests, properties; module and functor
    bodies included; not contracts or logic items), parents before children, with the lexical scope
    the expression is evaluated in. *)

(** {2 For Send} *)

val scheme : ctx -> scope -> Tast.expr -> Mty.t
(** A [Var]'s Mty before instantiation, as described above (the written scheme of a top-level, sig or
    .nli value, [(sendable a)] flags intact); any other expression's [mty]. *)

val var_name : Mty.t -> int -> string
(** The name [Mty.to_string] gives variable [id] of [m]: a, b, .. by first appearance. *)

val var_name_at : scope -> Tast.expr -> Mty.t -> int -> string
(** Variable [id] of [e]'s scheme [m] by name: for an .nli value, the name its written type gives
    it ([Par.reduce]'s [b]); otherwise [var_name m id]. *)

val variance : ctx -> Ty.path -> Variance.variance list
(** The variance table [Mty.sub] and [Mty.join] use. *)

val locals : scope -> (string * Ty.t) list
(** The local binders in scope, innermost first, a shadowed one left out, by their displayed names
    (as [capture.name]), with their types where known (fn, lambda and letrec parameters, letrec
    members, [let] patterns' variables, aliases and tuple components, match patterns likewise,
    [parallel] names); a binder of unknown type is left out. *)

val local_name : ctx -> at:int list -> string -> string
(** A local's displayed name (as [capture.name]) for a binder spelled [ml] whose atom lies under
    [at]. *)

type denotation =
  | DLocal of { name : string; binder : (Loc.span * int list) option; param : bool }
      (** a local; [param]: a top-level fn parameter *)
  | DTop of string list  (** a top-level user value, by def path *)
  | DNli of { qname : string list; prelude : bool }  (** an .nli val by qualified nl path *)
  | DOther

val denot : ctx -> scope -> Tast.expr -> denotation
(** What a [Var] denotes in [scope], by binder or by [Var.def]/[Var.nli] identity (never by
    spelling); [DOther] for any other expression. *)

val prelude_qname : Tast.expr -> string list option
(** The qualified nl path of the prelude .nli val a [Var] denotes, as [denot]'s [DNli { prelude = true }]
    (by [Var.nli] identity; a prelude val needs no scope); [None] for anything else. *)

(** {2 For Send's flow check} *)

val let_rigid : scope -> int list
(** The variables of the enclosing generalised let or letrec bindings ([Tast.file.let_gen]): the
    part of [rigid] a polymorphic local binding contributes. A demand-carrying value instantiated at
    one of them is at a polymorphic position, which cannot carry the demand. *)

val mty_unassumed : ctx -> scope -> Tast.expr -> Mty.t
(** [mty] without the annotation assumption at [e] itself: the value an annotation [(: e T)] checks. *)

val ctor_decl : ctx -> Ty.path -> string -> (int list * Mty.t list) option
(** A user or prelude constructor's parameters and the written Mty of its payloads ([plain] where
    nothing is written). *)

val field_decl : ctx -> Ty.path -> string -> (int list * Mty.t) option
(** A record field's type parameters and written Mty. *)

val expand : ctx -> string list -> Mty.expand
(** The file's written aliases seen from a module path ([Mty.expander]), which every written type of
    the file is zipped with. *)

val is_prefix : 'a list -> 'a list -> bool
(** [is_prefix pre l]: [l] starts with [pre] (paths; shared with the Once pass). *)

val parent : 'a list -> 'a list
(** A path without its last index. *)

val counter : int ref
(** The binding uid counter; process state reset by {!State.reset}. *)

val prelude_names : (string, string list) Hashtbl.t Lazy.t
(** The prelude [.nli] vals by OCaml name (forced by {!State.init}). *)
