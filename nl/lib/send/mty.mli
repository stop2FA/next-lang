(** Moded types (spec 07 §2.3, §5, §5.2): a [Ty.t] whose arrows carry a
    mode and whose type variables carry the [(sendable a)] flag.

    {b Arity.} Mty keeps the written arity: a written n-ary arrow is one [Arrow] with n parameters,
    and a plain [Ty] arrow chain (what [plain] builds) is unary arrows. [Arrow (_, [], _)] is
    ill-formed: [sub], [join] and [bind] raise [Invalid_argument] on it. [sub] is arity-aware
    (lower ⊑ upper; at the top, lower = value and upper = target, swapped under each arrow
    parameter):
    - equal arity: pointwise. Modes [Sendable ⊑ Local], parameters contravariant, result covariant.
    - lower n-ary [Arrow (m, [p1..pk], r)] against upper [Arrow (m', [p1'..pj'], rest)] with
      [j < k]: [m ⊑ m'], [pi' ⊑ pi] for [i < j], then the lower's remainder
      [Arrow (Local, [p(j+1)..pk], r)] ⊑ [rest]. The remainder is [Local] because the mode after
      the first arguments is [m ⊔ g(args)], which Mty cannot compute (07 §5.1), so this holds only
      when the upper's inner arrows demand nothing.
    - lower [Arrow (m, [p1..pj], inner)] against upper n-ary [Arrow (m', [p1'..pk'], r')] with
      [j < k]: [m ⊑ m'], [pi' ⊑ pi] for [i < j], then [inner ⊑ Arrow (m', [p(j+1)'..pk'], r')]. The
      lower's inner arrow must meet [m'], so a curried closure whose inner arrow is [Local] never
      satisfies a [Sendable] n-ary target.

    {b Failure paths} ([failure.at]) index the written shape. Under an arrow, [i] is parameter i
    and [arity] is the result. Under [Con] and [Tuple], [i] is the i-th argument. At an arity
    mismatch, the index is taken in the side with fewer parameters, and its result index stands
    for the remainder comparison above.

    {b Variance.} [~variance] gives one entry per constructor parameter. A missing entry (an
    unknown path, or a list shorter than the arguments) is [Inv], the sound default. The error-row
    pseudo-constructor ["$row"] is covariant, and its payloads compare positionally because both
    sides come from unified rows.

    {b Labels.} A mode violation is [`Mode] at an even number of enclosing arrow parameters and
    [`Demand] at an odd number: the rule is read contravariantly, so a demand on the value's
    parameter needs one on the target's, and a demand only on the target is accepted.
    [(sendable a)] is a constraint of the scheme, not of a position: a flagged variable on the
    value side whose target counterpart is unflagged is [`Var] wherever it occurs. Shapes that do
    not match (already a type error elsewhere) are accepted. In particular, an arrow value against
    a [Var] target is accepted silently (polymorphism). A caller checking a demand-carrying value at
    a polymorphic position (e.g. [(id (Par.spawn pool))]) must build the target from the instance
    type via [plain], not via [subst (bind scheme args) scheme]. *)

type mode = Sendable | Local

type t =
  | Arrow of mode * t list * t  (** one written n-ary arrow; a plain Ty arrow chain is unary arrows *)
  | Var of int * bool  (** type variable id, (sendable a) *)
  | Con of Ty.path * t list
      (** builtins included; an error row is [Con ({modpath = []; name = "$row"}, payloads)], one
          entry per tag with a payload, in the row's tag order (a row variable tail is dropped) *)
  | Tuple of t list

val plain : Ty.t -> t
(** Every arrow [Local] and unary, every [Var] unconstrained. *)

type expand = string list -> string -> Ast.ty list -> Ast.ty option
(** A written alias's body, its parameters substituted: [expand q n args] for [TName (q, n, args)]. *)

val expander : Tast.file -> string list -> expand
(** The [(type ..)] aliases of the file, module and functor bodies included, seen from a module
    path: a written [q.n] is looked up innermost-outward, as [inside @ q], then from each enclosing
    module, then from the top level. *)

val of_written : ?expand:expand -> Ast.ty -> Ty.t -> t
(** Zip. [(sendable T)] makes [T]'s zipped Mty Sendable when it is an arrow (an alias of an arrow
    type included) and flagged when it is a variable, with every occurrence of that variable
    flagged. Refinements and named arguments are transparent. A written alias whose name does not
    match the [Ty] constructor is zipped through its written body ([expand], none by default), so
    [(sendable cb)] with [(type cb (-> int int int))] keeps the written arity; any other shape
    mismatch is [plain] for that subtree.

    A written [(sendable a)] over a locally abstract constant ([Ty.is_abstract]) is
    [Var (id, true)], [id] the constant's id, and every occurrence of that constant is flagged too;
    a written bare name over a constant is never expanded as an alias of that name. *)

val abstract_id : Ty.path -> int option
(** A locally abstract constant's id (its [$abs] path), else None. *)

val index_var : string -> t
(** The local sentinel for a GADT constructor variable an index mentions other than through
    grade-reflecting constructors ([Grade] grades it G-Local). *)

val is_index_var : Ty.path -> bool

val unabstract : t -> t
(** A GADT-matching fn's locally abstract constants as the annotation variables they stand for
    ([Var (id, false)], [id] the constant's id); flagged ones are already [Var (id, true)]. Arm-local
    constants are kept. *)

type failure = { at : int list; kind : [ `Mode | `Demand | `Var | `Inv | `Arity ] }
(** child-index path inside the type (see Failure paths above) *)

val join : variance:(Ty.path -> Variance.variance list) -> t -> t -> (t, failure) result
(** Least upper bound under [sub]: covariant positions join and arrow parameters meet. The
    [(sendable a)] flag is or'ed at every position (it belongs to the scheme). Two invariant
    constructor arguments that are not [sub] of each other both ways (modes only) have no bound:
    [Error { kind = `Inv }] at that argument. Arrows of different arity are
    [Error { kind = `Arity }]. Any other shape mismatch keeps the first argument. *)

val sub : variance:(Ty.path -> Variance.variance list) -> t -> t -> failure option
(** [sub ~variance value target]: [None] when [value ⊑ target], else the first failure in
    left-to-right order. Never [`Inv] or [`Arity]. *)

val bind : t -> t -> (int * t) list
(** One-way matching of a scheme's Mty against an instance: each variable id of the first bound to
    the matching subterm of the second, first binding wins. Arity-aware, like [sub]: the common
    parameters pair positionally, and the side with more parameters keeps its rest as an arrow
    (with its own mode) matched against the other side's result. So a curried scheme matches an
    n-ary instance and vice versa. *)

val subst : (int * t) list -> t -> t
(** Replaces each bound variable by its term. The [(sendable a)] flag of a substituted variable is
    dropped. The obligation it carried (the instance argument is sendable) is checked by Grade at
    Send's requirement site 1, from the scheme. *)

val subst_keep : (int * t) list -> t -> t
(** [subst], except that a flagged variable replaced by a variable leaves that variable flagged: the
    obligation travels with the moded type until an instance makes it concrete, where Send's site 1
    checks it. A flagged variable replaced by any other term loses the flag, as with [subst]. *)

val to_string : t -> string
(** 02 §3.2 syntax with [(sendable ..)] where Sendable/flagged, in the written arity (a curried
    chain prints nested); variables named [a], [b], ... in order of first appearance (as
    [Ty.to_string]). *)

val requalify : names:string list -> into:string list -> t -> t
(** A signature item's Mty is written in the signature's own scope: each type [n] the signature
    declares is [Con ({ modpath = []; name = n }, _)]. [requalify ~names ~into] moves those to
    [{ modpath = into; name = n }], the path the sealed module (or a functor parameter's
    [["$param"; F; X]]) gives them, so Grade and [sub] see the type the client sees. *)
