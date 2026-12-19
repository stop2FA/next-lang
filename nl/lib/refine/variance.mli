(** Variance of type parameters, for refinement subtyping under type constructors:
    [{v : (list nat) | p} <: (list int)] needs [list] covariant.

    [list], [option], [result], [iarray] (and tuples, structurally) are covariant in every parameter;
    [ref], [array], [atomic], [mutex] and every other abstract type (prelude or a type its signature makes
    abstract) are invariant. A user type's parameter is covariant iff it occurs only positively in the
    definition: never under an invariant parameter of another type, in a mutable field, or in an arrow
    argument (contravariance is not tracked, so a double negation is still invariant); a parameter
    that does not occur (a phantom) is covariant. Recursive and mutually recursive types are solved
    as a greatest fixpoint: every parameter starts covariant and is demoted until nothing changes. *)

type variance = Co | Inv

type t

val table : Tydefs.t -> t
(** Computes the variance of every type once (lazily, on the first {!of_type}). *)

val of_type : t -> Ty.path -> variance list
(** One entry per type parameter, in order. A path with no known definition gives [[]]: callers
    treat a missing entry as [Inv]. *)
