(* the scripted [Ui_runtime.ENV] the UI tests run in, over [Ui_fake_dom]. Time is a
   manual clock (starting 2026-11-09T00:00:00Z) moved by [advance]; timers and intervals fire in due-time
   order, ties by issue order. Fetches queue FIFO with ids from 1 and resolve only by [complete]; an
   aborted one is dropped with a log line. Events reach listeners only through [fire_event]. Every trace
   and console line goes to the log; a stored value is never logged. Stdlib only, every Stdlib module
   qualified: module mode inlines this file inside its own [module Nl_rt]. *)

module Dom = Ui_fake_dom

type t = {
  mutable clock : float;
  mutable is_online : bool;
  dom_root : Ui_fake_dom.node;
  mutable fetches : (int * Ui.request * (Ui.reply -> unit) * [ `Pending | `Aborted | `Done ]) list;
  mutable timers : (float * int * int * (unit -> unit) * int option) list;
  mutable listeners : (int * string * (string option -> unit)) list;
  mutable storage : (string * string) list;
  mutable url : string;
  mutable focused : string option;
  mutable lines : string list;
  mutable next_fetch : int;
  mutable next_id : int;
  mutable seq : int;
}
[@@warning "-69"]

let create () : t =
  {
    clock = 1794182400000.;
    is_online = true;
    dom_root = Ui_fake_dom.create_element "div";
    fetches = [];
    timers = [];
    listeners = [];
    storage = [];
    url = "/";
    focused = None;
    lines = [];
    next_fetch = 0;
    next_id = 0;
    seq = 0;
  }

let root (e : t) : Ui_fake_dom.node = e.dom_root

let now (e : t) : float = e.clock

let online (e : t) : bool = e.is_online

let trace (e : t) (line : string) : unit = e.lines <- line :: e.lines

let console (e : t) (m : string) : unit = trace e ("log " ^ m)

let log (e : t) : string list = Stdlib.List.rev e.lines

let issue (e : t) (req : Ui.request) (k : Ui.reply -> unit) : int =
  e.next_fetch <- e.next_fetch + 1;
  e.fetches <- e.fetches @ [ (e.next_fetch, req, k, `Pending) ];
  e.next_fetch

let abort (e : t) (n : int) : unit =
  e.fetches <- Stdlib.List.map (fun (m, r, k, s) -> if m = n && s = `Pending then (m, r, k, `Aborted) else (m, r, k, s)) e.fetches

let complete (e : t) (n : int) (reply : Ui.reply) : unit =
  match Stdlib.List.find_opt (fun (m, _, _, _) -> m = n) e.fetches with
  | Some (_, _, _, `Aborted) -> trace e ("dropped stale key #" ^ Stdlib.string_of_int n)
  | Some (_, _, k, `Pending) ->
      e.fetches <- Stdlib.List.map (fun (m, r, k, s) -> if m = n then (m, r, k, `Done) else (m, r, k, s)) e.fetches;
      k reply
  | Some (_, _, _, `Done) | None -> trace e ("respond #" ^ Stdlib.string_of_int n ^ ": not pending")

let pending (e : t) : (int * string) list =
  Stdlib.List.filter_map
    (fun (n, (r : Ui.request), _, s) -> if s = `Pending then Some (n, Ui.meth_name r.Ui.meth ^ " " ^ r.Ui.url) else None)
    e.fetches

let request_text (e : t) (n : int) : string option =
  Stdlib.List.find_map
    (fun (m, (r : Ui.request), _, s) ->
      if m = n && s = `Pending then
        let head = Ui.meth_name r.Ui.meth ^ " " ^ r.Ui.url in
        let hs = Stdlib.List.map (fun (k, v) -> k ^ ": " ^ v) r.Ui.headers in
        let body = match r.Ui.body with Some b -> [ ""; b ] | None -> [] in
        Some (Stdlib.String.concat "\n" ((head :: hs) @ body))
      else None)
    e.fetches

let fresh_id (e : t) : int =
  e.next_id <- e.next_id + 1;
  e.next_id

let arm (e : t) (due : float) (id : int) (fn : unit -> unit) (every : int option) : unit =
  e.seq <- e.seq + 1;
  e.timers <- e.timers @ [ (due, e.seq, id, fn, every) ]

let set_timer (e : t) (ms : int) (fn : unit -> unit) : int =
  let id = fresh_id e in
  arm e (e.clock +. Stdlib.Float.of_int (Stdlib.max 0 ms)) id fn None;
  id

let set_interval (e : t) (ms : int) (fn : unit -> unit) : int =
  let id = fresh_id e in
  let ms = Stdlib.max 1 ms in
  arm e (e.clock +. Stdlib.Float.of_int ms) id fn (Some ms);
  id

let clear (e : t) (id : int) : unit = e.timers <- Stdlib.List.filter (fun (_, _, i, _, _) -> i <> id) e.timers

(* [advance e ms]: the timers that fire are those armed before the call (seq at most the
   seq counter captured at entry) with due <= now + ms, earliest due first, ties by seq; the clock is set to
   each one's due as it fires, then to the target. An interval re-arms at due + period keeping its seq, so it
   stays eligible (due strictly grows: a 1 ms interval fires 10 times over a 10 ms tick). A timer armed
   during the tick waits for the next one, so a zero-delay chain advances one hop per tick and terminates. *)
let advance (e : t) (ms : int) : unit =
  let target = e.clock +. Stdlib.Float.of_int (Stdlib.max 0 ms) in
  let armed = e.seq in
  let earlier (d1, s1, _, _, _) (d2, s2, _, _, _) = d1 < d2 || (d1 = d2 && s1 < s2) in
  let rec go () =
    let next =
      Stdlib.List.fold_left
        (fun acc tm ->
          let d, s, _, _, _ = tm in
          if d > target || s > armed then acc else match acc with Some best when earlier best tm -> acc | _ -> Some tm)
        None e.timers
    in
    match next with
    | None -> ()
    | Some (d, s, id, fn, every) ->
        clear e id;
        e.clock <- Stdlib.Float.max e.clock d;
        (match every with Some p -> e.timers <- e.timers @ [ (d +. Stdlib.Float.of_int p, s, id, fn, every) ] | None -> ());
        fn ();
        go ()
  in
  go ();
  e.clock <- Stdlib.Float.max e.clock target

let listen (e : t) (name : string) (f : string option -> unit) : int =
  let id = fresh_id e in
  e.listeners <- e.listeners @ [ (id, name, f) ];
  id

let unlisten (e : t) (id : int) : unit = e.listeners <- Stdlib.List.filter (fun (i, _, _) -> i <> id) e.listeners

let fire_event (e : t) (name : string) (payload : string) : unit =
  let removed = "storage-removed:" and stored = "storage:" in
  let after p = Stdlib.String.sub name (Stdlib.String.length p) (Stdlib.String.length name - Stdlib.String.length p) in
  let target, v =
    if Stdlib.String.starts_with ~prefix:removed name then (
      let k = after removed in
      e.storage <- Stdlib.List.remove_assoc k e.storage;
      (stored ^ k, None))
    else (
      if Stdlib.String.starts_with ~prefix:stored name then e.storage <- (after stored, payload) :: Stdlib.List.remove_assoc (after stored) e.storage;
      if name = "online" then e.is_online <- payload = "true";
      (name, Some payload))
  in
  Stdlib.List.iter (fun (_, n, f) -> if n = target then f v) e.listeners

let storage_set (e : t) (k : string) (v : string) : unit = e.storage <- (k, v) :: Stdlib.List.remove_assoc k e.storage

let storage_remove (e : t) (k : string) : unit = e.storage <- Stdlib.List.remove_assoc k e.storage

let replace_url (e : t) (u : string) : unit = e.url <- u

let navigate (e : t) (u : string) : unit = e.url <- u

let focus (e : t) (id : string) : unit = e.focused <- Some id
