(** A value computed at most once, on the first [force]. A raising thunk leaves the cell unforced. *)

type 'a t

val cell : (unit -> 'a) -> 'a t
val force : 'a t -> 'a
