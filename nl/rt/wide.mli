(** A count that needs more than 32 bits: microseconds since the epoch, epoch seconds. [int] natively, so every
    native caller may treat it as one; under [--target melange] it is [Int64.t]
    (the generated runtime core carries the melange variant). Shared runtime text that holds a [t] goes through
    these functions only, and writes a constant beyond 32 bits as [of_string "..."]. *)

type t = int

val zero : t
val one : t
val of_int : int -> t
val to_int : t -> int

val to_int_opt : t -> int option
(** [Some x] natively; under melange [None] outside -2^31..2^31-1. *)

val of_string : string -> t
(** [int_of_string] / [Int64.of_string]; raises [Failure] on a bad literal. *)

val to_string : t -> string
(** Decimal. *)

val to_float : t -> float

val of_float_floor : float -> t
(** The floor of [x], as a [t]. *)

val add : t -> t -> t
val sub : t -> t -> t
val mul : t -> t -> t
val neg : t -> t
val abs : t -> t
val succ : t -> t
val pred : t -> t

val div : t -> t -> t
(** Truncating, as [( / )]; raises [Division_by_zero]. *)

val rem : t -> t -> t
(** Its remainder, as [( mod )]. *)

val fdiv : t -> t -> t
(** Floor division: rounds toward negative infinity. *)

val fmod : t -> t -> t
(** [a - b * fdiv a b]: the sign of [b]. *)

val compare : t -> t -> int
val equal : t -> t -> bool
val min : t -> t -> t
val max : t -> t -> t

val max_int : t
(** The target's: [Stdlib.max_int] (2^62 - 1) natively, [Int64.max_int] under melange. *)

val min_int : t

val hash : t -> int
(** [Hashtbl.hash]; per target, never persisted. *)

val land_max_int : t -> t
(** [x land max_int], for the hash folds. *)

val us_per_second : t
val us_per_minute : t
val us_per_hour : t
val us_per_day : t
