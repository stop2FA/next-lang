(** A value reachable only under its lock (11 §4). A guard made with [~level] (> 0) may only be taken when
    every level held by this domain is smaller; otherwise [Lock_order] is raised before the mutex is touched.

    Poisoning: an exception that {!poisons} accepts, raised inside {!with_lock} or
    {!swap_lock}, marks the guard poisoned (the lock is still released and the exception re-raised); every later
    {!with_lock} or {!swap_lock} of that guard calls {!on_poisoned} with {!poisoned_message} instead of running its
    function. Nl_rt_web sets both hooks when it is linked: [poisons] accepts [Nl_rt.Aborted], [Stack_overflow] and
    [Out_of_memory], and [on_poisoned] is [Nl_rt.abort], so a contained abort inside a request handler or a host's
    [Nl_rt_web.with_request_boundary] cannot leave half-updated state for the next request. The defaults poison
    nothing (an abort elsewhere ends the process). *)

type 'a t

exception Lock_order of string

val held : int list Domain.DLS.key

val poisons : (exn -> bool) ref
(** Which exceptions raised inside a lock poison it; default none. *)

val on_poisoned : (string -> unit) ref
(** Called with {!poisoned_message} when a poisoned guard is locked; it should not return (when it does,
    [Failure poisoned_message] is raised). *)

val poisoned_message : string
val create : ?level:int -> (unit -> 'a) -> 'a t
val with_lock : 'a t -> ('a -> 'r) -> 'r
val swap_lock : 'a t -> ('a -> 'a * 'r) -> 'r
