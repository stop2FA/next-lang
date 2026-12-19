(** The browser environment: [Nl_rt_core.Ui_runtime.ENV] over [fetch],
    [AbortController], timers, [window]/[document] listeners, [localStorage], [history] and the console, with
    {!Nl_rt_browser_dom} as its DOM. Every string crosses through {!Nl_rt_boundary}.

    - [issue]: offline at issue sends nothing and answers [classify req ~online:false (Error (Rejected "offline"))];
      otherwise one [fetch] with its own [AbortController] and a [setTimeout] of [timeout_ms] that marks the request
      timed out and aborts it. A response reads [text ()] ([Ok]); a failed read is [Body_lost]; a rejection is
      [Rejected name], or [Timed_out] after the timeout; then [Ui.classify]. The callback always runs from a promise
      continuation, never inside [issue].
    - [abort id] aborts the controller; no callback runs for [id] afterwards.
    - [listen]: [hash] ([hashchange], [location.hash]), [key] ([keydown], [e.key]), [visibility]
      ([visibilitychange], ["true"]/["false"]), [online] ([online]/[offline]), [storage:<k>] ([storage] events whose
      [e.key] is [k], [e.newValue]); [unlisten] removes exactly the functions [listen] added. *)

include Nl_rt_core.Ui_runtime.ENV with module Dom = Nl_rt_browser_dom

val make : unit -> t
(** Calls [Dom.capture]; the root is [#nl-app], else [document.body]. *)

val run : t -> ('w, 'a) Nl_rt_core.Ui.program -> unit
(** [Ui_runtime.Make (this module)]'s [start]. *)

val query : t -> (string * string) list
(** [URLSearchParams(location.search)] entries. *)

val hash : t -> string
(** [location.hash]. *)

val storage_get : t -> string -> string option
(** [localStorage.getItem k]; [None] when absent or when storage throws. *)

val zone_opt : t -> string -> Nl_rt_core.Time.tz option
(** {!Nl_rt_browser_tz.tz_of_intl} at [Date.now ()], once per name per env (a [None] kept too). *)

val local_zone_opt : t -> Nl_rt_core.Time.tz option
(** The zone {!Nl_rt_browser_tz.local_name} names, through {!zone_opt}; once per env. *)
