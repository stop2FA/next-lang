(* The browser environment for Ui_runtime.Make: fetch with one AbortController
   and one timeout per request, timers, window/document listeners, localStorage, history and the console. Every
   string crosses through Nl_rt_boundary. Nothing reads a browser global at module initialisation. *)

module Dom = Nl_rt_browser_dom
module Ui = Nl_rt_core.Ui

type timer
type headers
type request_init
type response
type response_promise
type text_promise
type unit_promise
type js_error
type controller
type signal
type search_params
type iterator
type entry

let to_js = Nl_rt_boundary.to_js
let of_js = Nl_rt_boundary.of_js

external date_now : unit -> float = "now" [@@mel.scope "Date"]
external navigator_online : bool = "onLine" [@@mel.scope "navigator"]
external location_hash : string = "hash" [@@mel.scope "location"]
external location_search : string = "search" [@@mel.scope "location"]
external location_assign : string -> unit = "assign" [@@mel.scope "location"]
external history_replace_state : string Js.Nullable.t -> string -> string -> unit = "replaceState" [@@mel.scope "history"]
external storage_get_item : string -> string Js.Nullable.t = "getItem" [@@mel.scope "localStorage"]
external storage_set_item : string -> string -> unit = "setItem" [@@mel.scope "localStorage"]
external storage_remove_item : string -> unit = "removeItem" [@@mel.scope "localStorage"]
external console_log : string -> unit = "log" [@@mel.scope "console"]
external console_debug : string -> unit = "debug" [@@mel.scope "console"]
external set_timeout : (unit -> unit[@u]) -> int -> timer = "setTimeout"
external set_interval : (unit -> unit[@u]) -> int -> timer = "setInterval"
external clear_timeout : timer -> unit = "clearTimeout"
external clear_interval : timer -> unit = "clearInterval"
external search_params : string -> search_params = "URLSearchParams" [@@mel.new]
external search_params_entries : search_params -> iterator = "entries" [@@mel.send]
external entries_array : iterator -> entry array = "from" [@@mel.scope "Array"]
external entry_at : entry -> int -> string = "" [@@mel.get_index]
external headers_make : unit -> headers = "Headers" [@@mel.new]
external headers_append : headers -> string -> string -> unit = "append" [@@mel.send]
external headers_for_each : headers -> (string -> string -> unit[@u]) -> unit = "forEach" [@@mel.send]
external controller_make : unit -> controller = "AbortController" [@@mel.new]
external controller_signal : controller -> signal = "signal" [@@mel.get]
external controller_abort : controller -> unit = "abort" [@@mel.send]

external request_init :
  meth:(string[@mel.as "method"]) -> headers:headers -> ?body:string -> signal:signal -> unit -> request_init = ""
[@@mel.obj]

external fetch : string -> request_init -> response_promise = "fetch"
external response_then : response_promise -> (response -> unit[@u]) -> (js_error -> unit[@u]) -> unit = "then" [@@mel.send]
external response_status : response -> int = "status" [@@mel.get]
external response_headers : response -> headers = "headers" [@@mel.get]
external response_text : response -> text_promise = "text" [@@mel.send]
external text_then : text_promise -> (string -> unit[@u]) -> (js_error -> unit[@u]) -> unit = "then" [@@mel.send]
external promise_resolved : unit -> unit_promise = "resolve" [@@mel.scope "Promise"]
external unit_then : unit_promise -> (unit -> unit[@u]) -> unit = "then" [@@mel.send]
external error_nullable : js_error -> js_error Js.Nullable.t = "%identity"
external error_name : js_error -> string Js.Nullable.t = "name" [@@mel.get]
external error_message : js_error -> string Js.Nullable.t = "message" [@@mel.get]

type inflight = { controller : controller; watchdog : timer }

type t = {
  root : Dom.node;
  mutable next : int;
  mutable next_fetch : int;
  mutable fetches : (int * inflight) list;
  mutable timers : (int * timer) list;
  mutable listens : (int * (Dom.target * string * Dom.listener) list) list;
  mutable zones : (string * Nl_rt_core.Time.tz option) list;
  mutable local_zone : Nl_rt_core.Time.tz option option;
}

let make () : t =
  Dom.capture ();
  let root =
    match Dom.get_element_by_id "nl-app" with
    | Some n -> n
    | None -> ( match Dom.body () with Some b -> b | None -> failwith "Nl_rt.Ui.env: no #nl-app and no document.body")
  in
  { root; next = 0; next_fetch = 0; fetches = []; timers = []; listens = []; zones = []; local_zone = None }

let fresh (e : t) : int =
  e.next <- e.next + 1;
  e.next

let root (e : t) : Dom.node = e.root
let now (_ : t) : float = date_now ()
let online (_ : t) : bool = navigator_online
let console (_ : t) (m : string) : unit = console_log (to_js m)
let trace (_ : t) (l : string) : unit = console_debug (to_js l)

(* a JS error's field, as bytes; [d] when the value is null/undefined or lacks it *)
let error_field (get : js_error -> string Js.Nullable.t) (d : string) (x : js_error) : string =
  match Js.Nullable.toOption (error_nullable x) with
  | None -> d
  | Some x -> ( match Js.Nullable.toOption (get x) with Some s -> of_js s | None -> d)

(* the callback never runs inside [issue]: always from a promise continuation *)
let later (f : unit -> unit) : unit = unit_then (promise_resolved ()) (fun [@u] () -> f ())

let headers_of (h : headers) : (string * string) list =
  let acc = ref [] in
  headers_for_each h (fun [@u] v k -> acc := (of_js k, of_js v) :: !acc);
  List.rev !acc

(* fetch ids count from 1 on their own, as in Ui_test_env *)
let issue (e : t) (req : Ui.request) (k : Ui.reply -> unit) : int =
  e.next_fetch <- e.next_fetch + 1;
  let id = e.next_fetch in
  (if not navigator_online then later (fun () -> k (Ui.classify req ~online:false (Error (Ui.Rejected "offline"))))
   else
     let controller = controller_make () in
     let timed_out = ref false in
     let watchdog =
       set_timeout
         (fun [@u] () ->
           timed_out := true;
           controller_abort controller)
         req.Ui.timeout_ms
     in
     e.fetches <- (id, { controller; watchdog }) :: e.fetches;
     (* an aborted id has left the table: nothing runs for it *)
     let finish (r : (Ui.response, Ui.failure) result) : unit =
       match List.assoc_opt id e.fetches with
       | None -> ()
       | Some f ->
           clear_timeout f.watchdog;
           e.fetches <- List.remove_assoc id e.fetches;
           k (Ui.classify req ~online:true r)
     in
     let rejected (x : js_error) : unit = finish (Error (if !timed_out then Ui.Timed_out else Ui.Rejected (error_field error_name "Error" x))) in
     match
       let h = headers_make () in
       List.iter (fun (n, v) -> headers_append h (to_js n) (to_js v)) req.Ui.headers;
       fetch (to_js req.Ui.url)
         (request_init ~meth:(Ui.meth_name req.Ui.meth) ~headers:h ?body:(Option.map to_js req.Ui.body)
            ~signal:(controller_signal controller) ())
     with
     | p ->
         response_then p
           (fun [@u] r ->
             text_then (response_text r)
               (fun [@u] body -> finish (Ok (Ui.make_response (response_status r) (headers_of (response_headers r)) (of_js body))))
               (* a timeout that fires while the body is read aborts it: still Timed_out *)
               (fun [@u] x ->
                 finish (Error (if !timed_out then Ui.Timed_out else Ui.Body_lost (error_field error_message "body read failed" x)))))
           (fun [@u] x -> rejected x)
     | exception Js.Exn.Error x ->
         let name = match Js.Exn.name x with Some s -> of_js s | None -> "Error" in
         later (fun () -> finish (Error (Ui.Rejected name)))
     | exception _ -> later (fun () -> finish (Error (Ui.Rejected "Error"))));
  id

let abort (e : t) (id : int) : unit =
  match List.assoc_opt id e.fetches with
  | None -> ()
  | Some f ->
      e.fetches <- List.remove_assoc id e.fetches;
      clear_timeout f.watchdog;
      controller_abort f.controller

let set_timer (e : t) (ms : int) (f : unit -> unit) : int =
  let id = fresh e in
  let h =
    set_timeout
      (fun [@u] () ->
        e.timers <- List.remove_assoc id e.timers;
        f ())
      ms
  in
  e.timers <- (id, h) :: e.timers;
  id

let set_interval (e : t) (ms : int) (f : unit -> unit) : int =
  let id = fresh e in
  e.timers <- (id, set_interval (fun [@u] () -> f ()) ms) :: e.timers;
  id

let clear (e : t) (id : int) : unit =
  match List.assoc_opt id e.timers with
  | None -> ()
  | Some h ->
      e.timers <- List.remove_assoc id e.timers;
      clear_timeout h;
      clear_interval h

let storage_prefix = "storage:"

let listen (e : t) (name : string) (cb : string option -> unit) : int =
  let id = fresh e in
  let on tgt ev f = (tgt, ev, Dom.listen tgt ev f) in
  let win = Dom.window () and doc = Dom.document_events () in
  let regs =
    match name with
    | "hash" -> [ on win "hashchange" (fun _ -> cb (Some (of_js location_hash))) ]
    | "key" -> [ on doc "keydown" (fun ev -> cb (Dom.event_key ev)) ]
    | "visibility" -> [ on doc "visibilitychange" (fun _ -> cb (Some (if Dom.visible () then "true" else "false"))) ]
    | "online" -> [ on win "online" (fun _ -> cb (Some "true")); on win "offline" (fun _ -> cb (Some "false")) ]
    | n when String.starts_with ~prefix:storage_prefix n ->
        let key = String.sub n (String.length storage_prefix) (String.length n - String.length storage_prefix) in
        [ on win "storage" (fun ev -> if Dom.event_key ev = Some key then cb (Dom.event_new_value ev)) ]
    | _ -> []
  in
  e.listens <- (id, regs) :: e.listens;
  id

let unlisten (e : t) (id : int) : unit =
  match List.assoc_opt id e.listens with
  | None -> ()
  | Some regs ->
      e.listens <- List.remove_assoc id e.listens;
      List.iter (fun (tgt, ev, l) -> Dom.unlisten tgt ev l) regs

let storage_set (e : t) (k : string) (v : string) : unit =
  try storage_set_item (to_js k) (to_js v) with _ -> trace e ("storage-set failed " ^ k)

let storage_remove (e : t) (k : string) : unit = try storage_remove_item (to_js k) with _ -> trace e ("storage-remove failed " ^ k)

let storage_get (_ : t) (k : string) : string option =
  try Option.map of_js (Js.Nullable.toOption (storage_get_item (to_js k))) with _ -> None

let replace_url (_ : t) (url : string) : unit = history_replace_state Js.Nullable.null "" (to_js url)
let navigate (_ : t) (url : string) : unit = location_assign (to_js url)
let focus (_ : t) (id : string) : unit = match Dom.get_element_by_id id with Some n -> Dom.focus n | None -> ()

let query (_ : t) : (string * string) list =
  Array.to_list
    (Array.map (fun en -> (of_js (entry_at en 0), of_js (entry_at en 1))) (entries_array (search_params_entries (search_params location_search))))

let hash (_ : t) : string = of_js location_hash

(* one Intl read per zone name per env, its answer (None included) kept *)
let zone_opt (e : t) (name : string) : Nl_rt_core.Time.tz option =
  match List.assoc_opt name e.zones with
  | Some z -> z
  | None ->
      let z = Nl_rt_browser_tz.tz_of_intl ~name ~now_ms:(date_now ()) in
      e.zones <- (name, z) :: e.zones;
      (match z with
      | Some tz when tz.Nl_rt_core.Time.name <> name && not (List.mem_assoc tz.Nl_rt_core.Time.name e.zones) ->
          e.zones <- (tz.Nl_rt_core.Time.name, z) :: e.zones
      | _ -> ());
      z

let local_zone_opt (e : t) : Nl_rt_core.Time.tz option =
  match e.local_zone with
  | Some z -> z
  | None ->
      let z = match Nl_rt_browser_tz.local_name () with Some n -> zone_opt e n | None -> None in
      e.local_zone <- Some z;
      z

module Self = struct
  type nonrec t = t

  module Dom = Dom

  let root = root
  let now = now
  let online = online
  let issue = issue
  let abort = abort
  let set_timer = set_timer
  let set_interval = set_interval
  let clear = clear
  let listen = listen
  let unlisten = unlisten
  let storage_set = storage_set
  let storage_remove = storage_remove
  let replace_url = replace_url
  let navigate = navigate
  let focus = focus
  let console = console
  let trace = trace
end

module R = Nl_rt_core.Ui_runtime.Make (Self)

let run (e : t) (prog : ('w, 'a) Ui.program) : unit = ignore (R.start e prog)
