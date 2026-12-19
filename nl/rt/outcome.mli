(** [Outcome.t]: a call that completed, was refused before it ran, or whose result is unknown. *)

type ('a, 'e) t = Done of 'a | Refused of 'e | Unknown of 'e

val map : ('a -> 'b) -> ('a, 'e) t -> ('b, 'e) t
val bind : ('a, 'e) t -> ('a -> ('b, 'e) t) -> ('b, 'e) t
val to_result : ('a, 'e) t -> ('a, [ `Refused of 'e | `Unknown of 'e ]) result
