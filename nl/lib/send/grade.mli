(** Grade signatures (spec 07 §2.2, §2.3, §8): for every type, the parameters
    whose grade flows into the result, or [local] with the G-rule that made it so.

    {b Built-ins.} G-Base ([int], [float], [bool], [char], [string], [unit]) and G-Tuple; [list],
    [option], [iarray] are [Flows [0]] and [result] [Flows [0; 1]]; [atomic], [mutex] and
    [domain_local] are sendable ([Flows []], 07 G-Atomic/G-Mutex/G-DLocal: well-formedness of their
    argument is Send's check); [ref] and [array] are [Tlocal G_local]. An error row
    ([Con ("$row", payloads)]) is the join of its payloads. Refinements are already erased in
    [Mty] (G-Refine).

    {b User types} ([Tast.file.typedefs], zipped with the written types of the file's [TType]
    declarations by [Mty.of_written]): one least fixpoint over every declaration of the file, each
    starting at [Flows []] (the coinductive assumption of G-Data), raised to [Tlocal G_mut] by a
    mutable field (G-Mut) and to [Tlocal r] by a field whose grade is local by rule [r]. A GADT
    declaration is graded per constructor: a constructor variable flows from the type parameters whose
    result index is that variable or holds it only under grade-reflecting constructors (tuple, error row,
    a flowing parameter); any other occurrence makes it local.

    {b .nli types} (prelude and the file's imports, 07 §8): opaque is [Tlocal G_local] unless
    [sendable (audit ..)], then [Flows params]; a transparent one is computed by G-Data in the same
    fixpoint.

    {b Sig types} (07 §2.3): a [(type t)] a module's or functor's signature makes abstract is
    [Tlocal G_sig] to clients and [(type t sendable)] / [(type (box a) sendable)] is
    [Flows params]; [inside] the module (its path a prefix of [inside]) the body's grade is used.
    A functor parameter's abstract types are their declared grade everywhere. An unknown path is
    [Tlocal G_local]. *)

type rule = G_local | G_mut | G_arrow | G_var | G_sig

type grade = Sendable | Local of rule * string  (** the rule and the local component as written, "(ref int)" *)

type tsig = Tlocal of rule | Flows of int list  (** parameter indices whose grade flows into the result *)

type env

val env : Tast.file -> env

val tsig : env -> inside:string list -> Ty.path -> tsig

val of_mty : ?flagged:int list -> env -> inside:string list -> rigid:int list -> Mty.t -> grade
(** [rigid]: the variable ids that are G-Var local (the enclosing top-level fn's scheme variables
    without [(sendable a)]); every other variable is sendable, and a flagged one
    always is. A local arrow is G-Arrow. The component is the first local subterm, left to right,
    printed by [Mty.to_string].
    A locally abstract constant ([Ty.is_abstract]) is G-Var local unless its id is in [flagged]
    (the enclosing GADT-matching fn writes it [(sendable a)]; never an arm-local one). A GADT
    constructor variable's index sentinel ([Mty.index_var]) is G-Local. *)

val rule_name : rule -> string  (** "G-Local", "G-Mut", "G-Arrow", "G-Var", "G-Sig" *)

val warm_prelude : unit -> unit
(** Forces the prelude [.nli] declarations, which draw {!Ty.fresh_id}s ({!State.init}). *)
