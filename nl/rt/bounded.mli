(** [Nl_rt.Bounded]: state bounded by construction. No operation reads a clock: a
    time-dependent one takes [~now], milliseconds on a monotonic clock ([Nl_rt_eio.mono_to_stamp] under
    the ocaml target, [Ui.to_stamp] under melange). *)

type stamp = float

type policy = Lru | Fifo

type added = Stored | Too_heavy

type pushed = Pushed | Full

module Cache : sig
  type ('k, 'v) t

  (** [make ~cap ()] holds at most [cap] entries whose weights sum to at most [max_weight]. Defaults:
      [policy] Lru, [weight] 1 per entry, [max_weight] = [cap] (always: a custom [weight] without
      [max_weight] bounds the weight sum by [cap]), no expiry. With [ttl_ms], an entry stored at [s]
      is expired from [now >= s + ttl_ms]. *)
  val make : cap:int -> ?policy:policy -> ?weight:('v -> int) -> ?max_weight:int -> ?ttl_ms:int -> unit -> ('k, 'v) t

  (** The live value at the key; an expired one is removed and [None]. A hit is the most recently used
      under Lru; under Fifo nothing moves. *)
  val find_opt : ('k, 'v) t -> now:stamp -> 'k -> 'v option

  (** [Too_heavy] when the value alone outweighs [max_weight], and the cache is unchanged; else
      [Stored]: the expired entries at the recency head go, the key's value is replaced (Lru: it becomes
      the most recently used; Fifo: it keeps its place) or added, and entries are evicted from the head
      until both bounds hold, never the one just stored. *)
  val add : ('k, 'v) t -> now:stamp -> 'k -> 'v -> added

  val remove : ('k, 'v) t -> 'k -> unit
  val length : ('k, 'v) t -> int

  (** The sum of the stored values' weights (keys do not count). *)
  val weight : ('k, 'v) t -> int

  (** Removes every expired entry (O(length)). *)
  val sweep : ('k, 'v) t -> now:stamp -> unit

  val clear : ('k, 'v) t -> unit
end

module Queue : sig
  type 'a t

  val make : cap:int -> 'a t

  (** [Full] when [cap] items are queued, and the item is not queued; nothing is dropped. *)
  val push : 'a t -> 'a -> pushed

  val pop_opt : 'a t -> 'a option
  val length : 'a t -> int
end
