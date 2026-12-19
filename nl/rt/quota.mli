(** [Nl_rt.Quota]: an atomic refined counter, safe across domains. *)

type t

type spent = Spent | Exhausted

(** [make ~limit] holds [limit] units. Raises [Invalid_argument "Quota.make"] when [limit <= 0]. *)
val make : limit:int -> t

(** [spend q n] takes [n] units atomically: [Spent] iff [n <= remaining q] (then they are taken), else
    [Exhausted] and nothing is taken. A negative [n] counts as 0. *)
val spend : t -> int -> spent

(** The units not yet spent. *)
val remaining : t -> int

(** The [limit] given to [make]. *)
val limit : t -> int

(** Restores the full [limit]. *)
val reset : t -> unit
