(** Zones from [Intl]. A browser has no TZif; [Intl.DateTimeFormat] with
    [timeZoneName: "longOffset"] is the truthful source of a zone's offset at an instant. *)

val offset_at : string -> float -> int option
(** [offset_at name ms]: the zone's offset (seconds east) at [ms] milliseconds since the epoch; [None] when
    [Intl] throws (an unknown zone, no [Intl]) or the name part is not [GMT], [GMT±HH:MM] or [GMT±HH:MM:SS]. *)

val tz_of_intl : name:string -> now_ms:float -> Nl_rt_core.Time.tz option
(** The zone [name] between [now − 1826 d] and [now + 7305 d] (5 and 20 years): one [Intl] formatter, a probe
    every 15 days from the window's start, each change of offset bisected to the second (the scan restarts at
    the change, so two changes inside one step are both found, but a change that reverts to the earlier offset
    within one step is missed); [trans] in microseconds, [offsets] deduplicated
    with [offsets.(0)] the window start's, [rule = None], so outside the window the edge offset applies;
    [name] is the formatter's [resolvedOptions().timeZone] (the canonical spelling), else [name] as given.
    About 610 probes plus about 21 per transition (≈ 1660 [Intl] calls for a zone with 50). [None] when
    [now_ms] is not finite or any probe fails. *)

val local_name : unit -> string option
(** [Intl.DateTimeFormat().resolvedOptions().timeZone]; [None] when [Intl] is missing or names no zone. *)
