(* [Nl_rt.Ui_test], a UI program run by [Ui_runtime.Make] in [Ui_test_env] and
   rendered into [Ui_fake_dom]. Each step ([start], [send], [respond], [tick], [fire], [click], [input],
   [select], [submit], [press], [release]) returns the same mutated record: ui.nli makes the handle [once],
   so nl cannot use a consumed one again. [click] / [input] / [select] / [submit] / [press] act as
   a browser would: a missing or disabled element logs a line and dispatches nothing. [select] picks an option
   as a user does: it sets the select's value through the select rule and fires [change]; a value no enabled
   option has logs a line instead. [submit] takes the caller's fields minus the entry of a named select that
   form data omits (the select rule, Ui_fake_dom.omitted_fields). [press] records the live node at an id, by
   identity, with its ancestors; [release] clicks it if it is still the node at that id, else, as a browser
   delivers the click to the nearest common ancestor, fires the first click handler among the ancestors of
   the node now there that were also the pressed node's ancestors, and logs the replacement either way.
   The record holds the runtime's operations as
   closures rather than [R.t]: module mode prints a module's type entries before its values, and [R] is a
   value entry. Stdlib only, every Stdlib module qualified: module mode inlines this file inside its own
   [module Nl_rt]. *)

module R = Ui_runtime.Make (Ui_test_env)

type ('w, 'a) t = { get : unit -> 'w; put : 'a -> unit; env : Ui_test_env.t; mutable pressed : (int * int list) option } [@@warning "-69"]

let start (p : ('w, 'a) Ui.program) : ('w, 'a) t =
  let r = R.start (Ui_test_env.create ()) p in
  { get = (fun () -> R.world r); put = R.dispatch r; env = R.env r; pressed = None }

let send (t : ('w, 'a) t) (a : 'a) : ('w, 'a) t =
  t.put a;
  t

let respond (t : ('w, 'a) t) (n : int) (o : (Ui.response, Ui.error) Outcome.t) : ('w, 'a) t =
  Ui_test_env.complete t.env n (Ui.reply_of_outcome o);
  t

let tick (t : ('w, 'a) t) (ms : int) : ('w, 'a) t =
  Ui_test_env.advance t.env ms;
  t

let fire (t : ('w, 'a) t) (name : string) (payload : string) : ('w, 'a) t =
  Ui_test_env.fire_event t.env name payload;
  t

let at_element (t : ('w, 'a) t) (verb : string) (id : string) (act : Ui_fake_dom.node -> string option) : ('w, 'a) t =
  let say m = Ui_test_env.trace t.env (verb ^ " #" ^ id ^ ": " ^ m) in
  (match Ui_fake_dom.find_by_id (Ui_test_env.root t.env) id with
  | None -> say "no element"
  | Some n when Ui_fake_dom.is_disabled n -> say "disabled"
  | Some n -> ( match act n with Some m -> say m | None -> ()));
  t

let on_element (t : ('w, 'a) t) (verb : string) (id : string) (ev : string) (e : Ui_fake_dom.event) (before : Ui_fake_dom.node -> string option) : ('w, 'a) t =
  at_element t verb id (fun n -> match before n with Some m -> Some m | None -> if Ui_fake_dom.fire n ev e then None else Some "no handler")

let click (t : ('w, 'a) t) (id : string) : ('w, 'a) t =
  on_element t "click" id "click" { Ui_fake_dom.value = ""; fields = []; prevented = false } (fun _ -> None)

let press (t : ('w, 'a) t) (id : string) : ('w, 'a) t =
  t.pressed <- None;
  at_element t "press" id (fun n ->
      t.pressed <- Some (Ui_fake_dom.node_id n, Ui_fake_dom.ancestor_ids n);
      None)

let release (t : ('w, 'a) t) (id : string) : ('w, 'a) t =
  match t.pressed with
  | None ->
      Ui_test_env.trace t.env ("release #" ^ id ^ ": nothing pressed");
      t
  | Some (nid, among) ->
      t.pressed <- None;
      let e = { Ui_fake_dom.value = ""; fields = []; prevented = false } in
      on_element t "release" id "click" e (fun n ->
          if Ui_fake_dom.node_id n = nid then None
          else
            match Ui_fake_dom.find_click_ancestor among n with
            | None -> Some "pressed node replaced; no handler"
            | Some a ->
                ignore (Ui_fake_dom.fire a "click" e);
                Some ("pressed node replaced; click on " ^ Ui_fake_dom.label a))

let input (t : ('w, 'a) t) (id : string) (v : string) : ('w, 'a) t =
  on_element t "input" id "input" { Ui_fake_dom.value = v; fields = []; prevented = false } (fun n ->
      Ui_fake_dom.set_property n (Ui.P_value v);
      None)

let select (t : ('w, 'a) t) (id : string) (v : string) : ('w, 'a) t =
  on_element t "select" id "change" { Ui_fake_dom.value = v; fields = []; prevented = false } (fun n ->
      if not (Ui_fake_dom.is_select n) then Some "not a select"
      else if Ui_fake_dom.has_option n v then (
        Ui_fake_dom.set_property n (Ui.P_value v);
        None)
      else Some ("no option \"" ^ v ^ "\""))

let submit (t : ('w, 'a) t) (id : string) (fields : (string * string) list) : ('w, 'a) t =
  let omitted = match Ui_fake_dom.find_by_id (Ui_test_env.root t.env) id with Some n -> Ui_fake_dom.omitted_fields n | None -> [] in
  let fields = Stdlib.List.filter (fun (k, _) -> not (Stdlib.List.mem k omitted)) fields in
  on_element t "submit" id "submit" { Ui_fake_dom.value = ""; fields; prevented = false } (fun _ -> None)

let world (t : ('w, 'a) t) : 'w = t.get ()

let html (t : ('w, 'a) t) : string = Ui_fake_dom.to_html (Ui_test_env.root t.env)

let pending (t : ('w, 'a) t) : (int * string) list = Ui_test_env.pending t.env

let request_text (t : ('w, 'a) t) (n : int) : string option = Ui_test_env.request_text t.env n

let log (t : ('w, 'a) t) : string list = Ui_test_env.log t.env

let response (status : int) (body : string) : Ui.response = Ui.make_response status [] body

(* [stop] clears every timer, interval and listener, but does not abort in-flight fetches: a later
   [respond] still steps the program. *)
let stop (t : ('w, 'a) t) : unit =
  Stdlib.List.iter (fun (_, _, id, _, _) -> Ui_test_env.clear t.env id) t.env.Ui_test_env.timers;
  Stdlib.List.iter (fun (id, _, _) -> Ui_test_env.unlisten t.env id) t.env.Ui_test_env.listeners
