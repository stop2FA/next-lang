(** Parallelism over domainslib (11 §4). No mutable top-level state; [with_pool] is the only
    function that creates a pool and installs [Task.run]. *)

type pool
type 'a promise

val with_pool : 'env -> int -> (pool -> 'a) -> 'a
(** [with_pool env n f]: [n] domains including the caller. [env] is unused; it is a parameter so
    that no parallel task can reach it, and polymorphic so that [nl_rt] does not depend on eio. Must
    not be nested in a parallel section. *)

val map : pool -> ('a -> 'b) -> 'a list -> 'b list
val for_ : pool -> int -> int -> (int -> unit) -> unit
(** Half-open [\[lo, hi)]. *)

val grain : int
val reduce : pool -> ('a -> 'a -> 'a) -> 'a -> 'a list -> 'a
val async : pool -> (unit -> 'a) -> 'a promise
val await : pool -> 'a promise -> 'a
val spawn : pool -> (unit -> 'a) -> 'a promise
val join : pool -> 'a promise -> 'a

module Dls : sig
  val new_ : (unit -> 'a) -> 'a Domain.DLS.key
  val get : 'a Domain.DLS.key -> 'a
  val set : 'a Domain.DLS.key -> 'a -> unit
end
