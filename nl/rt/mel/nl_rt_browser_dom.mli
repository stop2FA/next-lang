(** The browser DOM: [Nl_rt_core.Ui_render.DOM] over the page's own nodes. {!capture} reads,
    once, every method the renderer calls from its prototype ([Document], [Node], [Element], [EventTarget],
    [HTMLElement]); every call then goes through the captured function with the receiver first, so a named
    form ([document.createElement]) or a named control ([form.appendChild]) cannot redirect it. Strings cross
    through {!Nl_rt_boundary}. Nothing reads [document] or [window] before {!capture}. *)

include Nl_rt_core.Ui_render.DOM

val capture : unit -> unit
(** Reads the prototypes' methods (idempotent). Every other function fails before it. *)

(** {1 For [Nl_rt_browser_env]} *)

type target
(** An event target: [window], [document] or a node. *)

type listener

val window : unit -> target
val document_events : unit -> target
val listen : target -> string -> (event -> unit) -> listener
(** [addEventListener] through the captured function; the result is the bound function, for {!unlisten}. *)

val unlisten : target -> string -> listener -> unit
val event_key : event -> string option
(** [e.key] ([keydown], [storage]); [None] when null. *)

val event_new_value : event -> string option
(** [e.newValue] ([storage]); [None] when null. *)

val get_element_by_id : string -> node option
val body : unit -> node option
val visible : unit -> bool
(** [document.visibilityState = "visible"], through the captured getter. *)

val focus : node -> unit
