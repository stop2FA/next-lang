(* GADT pattern refinement. Pure over [Ty] and [Env]: the only mutations are the links [refine] makes to
   the cells of [fresh], the links [skolemize] makes to still-unbound cells, and the level lowering that
   linking implies ([Ty.adjust]). *)

type eqs = (Ty.path * Ty.t) list

type outcome =
  | Refined of eqs  (** the NEW equations, in the order found; the result's cells are linked *)
  | Impossible of Ty.t * Ty.t  (** the clashing pair (scrutinee side, result side), expanded *)
  | Not_abstract of [ `Flexible of Ty.t | `Abstract_type of Ty.path | `Unknown_scrutinee ]

(** [refine ~known ~eqs ~fresh ~scrut ~result] walks the scrutinee type [scrut] against a GADT
    constructor's instantiated result type [result]. Constants are expanded through [eqs] and
    through the equations added so far in the same walk (an equation found at one index is in
    force for the rest of the walk).
    - A cell of [fresh] (on either side) meets anything: it is linked to the other side as written
      (unexpanded); a link that would make the cell occur in its image (through equations too)
      is [Impossible].
    - A locally abstract constant [c] without equation meets [T] other than itself: the equation
      [c = T] is added ([Impossible] when [T] mentions [c] after expansion; [`Flexible v], or
      [`Unknown_scrutinee] with [~unknown:true], when [T] mentions after expansion an unbound
      variable [v] not in [fresh], which the arm could otherwise bind for good). A constant on the
      scrutinee side is the one equated when both sides are constants.
    - Two [TCon]s: same path, known: recurse on the arguments ([Impossible] on an arity
      mismatch); same path not known: no recursion (an abstract constructor need not be
      injective), [Refined] with nothing new iff the two are [Ty.equal] under the equations, else
      [`Abstract_type p]; different paths both [known]: [Impossible]; otherwise
      [`Abstract_type p] for the first unknown head (scrutinee side first). A [$abs] constant is
      never compared as a head.
    - Arrow/tuple/constructor shape clash (tuple arity included): [Impossible], except that a
      [TCon] whose head is not [known] meeting an arrow or tuple is [`Abstract_type].
    - Rows: equal (under the equations) or [`Flexible] of the scrutinee row ([`Unknown_scrutinee]
      with [~unknown:true], though a row is not a variable).
    - An unbound variable not in [fresh] meeting a non-[fresh] part of the other side:
      [`Flexible v] ([`Unknown_scrutinee] with [~unknown:true] when it is a scrutinee variable);
      that variable is never linked.
    [fresh] is the list of all instantiation cells of the enclosing constructor patterns,
    not only the current one's. The walk stops at the first non-[Refined] outcome: links made to
    [fresh] cells before an [Impossible] or [Not_abstract] are left in place (the arm is
    discarded or reported). *)
val refine :
  unknown:bool -> known:(Ty.path -> bool) -> eqs:eqs -> fresh:Ty.tv ref list -> scrut:Ty.t -> result:Ty.t -> outcome

(** Each still-unbound cell (its own contents [Unbound]) is linked to a fresh arm-local constant
    named after it ([Ty.abstract ~arm:true name], printed [name']); the new constants, in order.
    Cells already linked are skipped. Same-named cells get distinct names: the k-th (from 0)
    unbound cell named [n] prints [n] followed by k+1 primes ([n'], [n''], ...). *)
val skolemize : (Ty.tv ref * string) list -> Ty.path list

(** The first constant of the list occurring in the type (links followed; equations NOT expanded,
    rows' payloads included), if any. Equations are NOT expanded because outside the arm
    the constant has no equation; an outer variable that absorbed the arm-local type is linked
    and found through [repr]. *)
val escapes : Ty.path list -> Ty.t -> Ty.path option

(** A known type constructor at the site: a built-in ([Env.builtin_types], unqualified) or a type
    with a visible variant, record, GADT or alias definition. Prelude opaque types
    ([Hashtbl.t]), signature-abstract types, functor-parameter types ([$param] paths) and unknown
    paths are not known; a [$abs] constant is not a type constructor (false). *)
val known : Env.t -> Ty.path -> bool

(** The trigger scan: some constructor pattern anywhere in the expression (lambdas,
    letrecs, lets and matches included) resolves, in [env], to a GADT constructor. *)
val gadt_matching : Env.t -> Ast.expr -> bool

(** [possible env ~eqs ci ty]: may a value of the column type [ty] be built by the GADT
    constructor [ci], under the equations [eqs]? The constructor is instantiated on fresh cells
    (at the maximal level, so no level of [ty] is lowered) and its result refined against [ty]
    ([refine ~unknown:false]); cells left unbound are skolemised to throw-away arm-local
    constants. [Some (args, eqs')]: the constructor's argument types at that column and the
    equations in force under it ([eqs] followed by the new ones); [Not_abstract] keeps the
    constructor with [eqs] unchanged (conservative); [None] only on [Impossible].
    Non-destructive: only the fresh cells are linked. *)
val possible : Env.t -> eqs:eqs -> Env.ctor_info -> Ty.t -> (Ty.t list * eqs) option
