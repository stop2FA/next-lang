(* the interpreter. [Make (E)] holds the world in a ref and drains one FIFO action queue (a dispatch during a step
   enqueues); each step is update, view w' and subs w' computed (a raise in any of the three leaves the world, the DOM
   and the subscriptions as they were and issues no effect), then store, render, the subscription diff (start/stop
   through E, keyed by Ui.sub_key, one timer or listener per key; the table maps a key to every callback the current
   list has for it, in list order, so a key present twice delivers to each, in list order, all enqueued before one
   drain), then the effects in list order (Fx_batch flattened). [start] is init, render, subs, effects. Every Ui.every
   is clamped to >= 1 ms and every Ui.delay to >= 0 ms (the --no-refine fallback). A fetch issued while [E.online] is
   false is not sent: its continuation receives [Reply_refused Offline].
   In-flight fetches are an existential table. A load-issued fetch with
   [supersedes = Some k_old] first aborts every in-flight load-issued fetch with the same method, the same
   URL path (before '?') and a key structurally equal to [k_old], and each aborted continuation receives
   [Reply_unknown (Lost "superseded")], so no slot is left Loading. The key types are comparable (the
   checker requires it), but the table erases them, so the one structural compare goes through Stdlib.Obj.repr:
   a type-erasing cast, never a representation test, and the only Obj use in the UI runtime ([same_key]).
   Obj.repr erases types, so equal immediates of different types compare equal; the same method and URL
   path are still required, and the result is a visible Failed, never a stuck slot. The
   stale-drop-by-key rule of Ui.settle is the guarantee; abort is an optimisation.
   Stdlib only, every Stdlib module qualified: module mode inlines this file inside its own [module Nl_rt]. *)

module type ENV = sig
  type t

  module Dom : Ui_render.DOM

  val root : t -> Dom.node
  val now : t -> float
  val online : t -> bool
  val issue : t -> Ui.request -> (Ui.reply -> unit) -> int
  val abort : t -> int -> unit
  val set_timer : t -> int -> (unit -> unit) -> int
  val set_interval : t -> int -> (unit -> unit) -> int
  val clear : t -> int -> unit
  val listen : t -> string -> (string option -> unit) -> int
  val unlisten : t -> int -> unit
  val storage_set : t -> string -> string -> unit
  val storage_remove : t -> string -> unit
  val replace_url : t -> string -> unit
  val navigate : t -> string -> unit
  val focus : t -> string -> unit
  val console : t -> string -> unit
  val trace : t -> string -> unit
end

module Make (E : ENV) : sig type ('w, 'a) t val start : E.t -> ('w, 'a) Ui.program -> ('w, 'a) t val dispatch : ('w, 'a) t -> 'a -> unit val world : ('w, 'a) t -> 'w val env : ('w, 'a) t -> E.t end = struct
  module Rd = Ui_render.Make (E.Dom)

  type 'a pending = Pending : { id : int; key : 'k; from_load : bool; meth : Ui.meth; path : string; on : Ui.reply -> 'a } -> 'a pending

  type ('w, 'a) t = {
    env : E.t;
    prog : ('w, 'a) Ui.program;
    world : 'w ref;
    queue : 'a Stdlib.Queue.t;
    mutable draining : bool;
    mutable subs : (string * ('a Ui.sub list * int list)) list;
    mutable inflight : 'a pending list;
    mutable rd : 'a Rd.t option;
  }

  let world (t : ('w, 'a) t) : 'w = !(t.world)

  let env (t : ('w, 'a) t) : E.t = t.env

  let path_of (url : string) : string = match Stdlib.String.index_opt url '?' with Some i -> Stdlib.String.sub url 0 i | None -> url

  let same_key (a : Stdlib.Obj.t) (b : Stdlib.Obj.t) : bool = try Stdlib.compare a b = 0 with Stdlib.Invalid_argument _ -> false

  let rec flatten (fx : 'a Ui.fx) (acc : 'a Ui.fx list) : 'a Ui.fx list =
    match fx with Ui.Fx_none -> acc | Ui.Fx_batch l -> Stdlib.List.fold_right flatten l acc | _ -> fx :: acc

  let render (t : ('w, 'a) t) (n : 'a Ui.node) : unit = match t.rd with Some r -> Rd.render r n | None -> ()

  let rec dispatch (t : ('w, 'a) t) (a : 'a) : unit =
    Stdlib.Queue.push a t.queue;
    drain t

  and drain (t : ('w, 'a) t) : unit =
    if not t.draining then (
      t.draining <- true;
      Stdlib.Fun.protect
        ~finally:(fun () -> t.draining <- false)
        (fun () ->
          while not (Stdlib.Queue.is_empty t.queue) do
            step t (Stdlib.Queue.pop t.queue)
          done))

  and step (t : ('w, 'a) t) (a : 'a) : unit =
    let w, fxs = t.prog.Ui.update !(t.world) a in
    let n = t.prog.Ui.view w in
    let subs = t.prog.Ui.subs w in
    t.world := w;
    render t n;
    apply_subs t subs;
    perform_all t fxs

  and deliver (t : ('w, 'a) t) (key : string) (pick : 'a Ui.sub -> 'a option) : unit =
    match Stdlib.List.assoc_opt key t.subs with
    | Some (ss, _) ->
        Stdlib.List.iter (fun s -> match pick s with Some a -> Stdlib.Queue.push a t.queue | None -> ()) ss;
        drain t
    | None -> ()

  and start_sub (t : ('w, 'a) t) (key : string) (s : 'a Ui.sub) : int list =
    let bool_of p = p = Some "true" in
    match s with
    | Ui.Every (ms, _) ->
        [ E.set_interval t.env (Stdlib.max 1 ms) (fun () ->
              deliver t key (fun s -> match s with Ui.Every (_, f) -> Some (f (E.now t.env)) | _ -> None)) ]
    | Ui.On_hash _ ->
        [ E.listen t.env "hash" (fun p ->
              deliver t key (fun s -> match (s, p) with Ui.On_hash f, Some v -> Some (f v) | _ -> None)) ]
    | Ui.On_key _ ->
        [ E.listen t.env "key" (fun p ->
              deliver t key (fun s -> match (s, p) with Ui.On_key f, Some v -> Some (f v) | _ -> None)) ]
    | Ui.On_visibility _ ->
        [ E.listen t.env "visibility" (fun p ->
              deliver t key (fun s -> match s with Ui.On_visibility f -> Some (f (bool_of p)) | _ -> None)) ]
    | Ui.On_online _ ->
        [ E.listen t.env "online" (fun p ->
              deliver t key (fun s -> match s with Ui.On_online f -> Some (f (bool_of p)) | _ -> None)) ]
    | Ui.On_storage (k, _) ->
        [ E.listen t.env ("storage:" ^ k) (fun p ->
              deliver t key (fun s -> match s with Ui.On_storage (_, f) -> Some (f p) | _ -> None)) ]

  and apply_subs (t : ('w, 'a) t) (subs : 'a Ui.sub list) : unit =
    let old = Stdlib.List.filter_map (fun (k, (ss, _)) -> match ss with s :: _ -> Some (k, s) | [] -> None) t.subs in
    let started, stopped, _ = Ui.sub_diff old subs in
    let all k = Stdlib.List.filter (fun s -> Ui.sub_key s = k) subs in
    Stdlib.List.iter
      (fun k ->
        (match Stdlib.List.assoc_opt k t.subs with
        | Some (Ui.Every _ :: _, ids) -> Stdlib.List.iter (E.clear t.env) ids
        | Some (_, ids) -> Stdlib.List.iter (E.unlisten t.env) ids
        | None -> ());
        E.trace t.env ("sub- " ^ k))
      stopped;
    t.subs <- Stdlib.List.filter_map (fun (k, (_, ids)) -> if Stdlib.List.mem k stopped then None else Some (k, (all k, ids))) t.subs;
    Stdlib.List.iter
      (fun (k, s) ->
        t.subs <- t.subs @ [ (k, (all k, [])) ];
        let ids = start_sub t k s in
        t.subs <- Stdlib.List.map (fun (k', (s', ids')) -> if k' = k then (k', (s', ids)) else (k', (s', ids'))) t.subs;
        E.trace t.env ("sub+ " ^ k))
      started

  and perform_all (t : ('w, 'a) t) (fxs : 'a Ui.fx list) : unit =
    Stdlib.List.iter (perform t) (Stdlib.List.fold_right flatten fxs [])

  and perform (t : ('w, 'a) t) (fx : 'a Ui.fx) : unit =
    match fx with
    | Ui.Fx_none | Ui.Fx_batch _ -> ()
    | Ui.Fx_delay (ms, a) ->
        let ms = Stdlib.max 0 ms in
        E.trace t.env ("delay " ^ Stdlib.string_of_int ms);
        Stdlib.ignore (E.set_timer t.env ms (fun () -> dispatch t a))
    | Ui.Fx_storage_set (k, v) ->
        E.storage_set t.env k v;
        E.trace t.env ("storage-set " ^ k)
    | Ui.Fx_storage_remove k ->
        E.storage_remove t.env k;
        E.trace t.env ("storage-remove " ^ k)
    | Ui.Fx_replace_url u ->
        E.replace_url t.env u;
        E.trace t.env ("replace-url " ^ u)
    | Ui.Fx_navigate u ->
        E.navigate t.env u;
        E.trace t.env ("navigate " ^ u)
    | Ui.Fx_focus i ->
        E.focus t.env i;
        E.trace t.env ("focus " ^ i)
    | Ui.Fx_log m -> E.console t.env m
    | Ui.Fx_fetch f ->
        let meth = f.Ui.req.Ui.meth and path = path_of f.Ui.req.Ui.url in
        (match f.Ui.supersedes with
        | Some k_old when f.Ui.from_load ->
            let old = Stdlib.Obj.repr k_old in
            let hit, keep =
              Stdlib.List.partition
                (fun e -> match e with Pending p -> p.from_load && p.meth = meth && p.path = path && same_key (Stdlib.Obj.repr p.key) old)
                t.inflight
            in
            t.inflight <- keep;
            Stdlib.List.iter
              (fun e ->
                match e with
                | Pending p ->
                    E.abort t.env p.id;
                    E.trace t.env ("abort #" ^ Stdlib.string_of_int p.id ^ " (superseded)");
                    dispatch t (p.on (Ui.Reply_unknown (Ui.Lost "superseded"))))
              hit
        | _ -> ());
        if not (E.online t.env) then (
          E.trace t.env ("fetch offline " ^ Ui.meth_name meth ^ " " ^ f.Ui.req.Ui.url);
          dispatch t (f.Ui.on (Ui.Reply_refused Ui.Offline)))
        else
          let idr = ref None and early = ref None in
          let on = f.Ui.on in
          let id =
            E.issue t.env f.Ui.req (fun r ->
                match !idr with
                | None -> early := Some r
                | Some id ->
                    let mine e = match e with Pending p -> p.id = id in
                    if Stdlib.List.exists mine t.inflight then (
                      t.inflight <- Stdlib.List.filter (fun e -> not (mine e)) t.inflight;
                      dispatch t (on r)))
          in
          idr := Some id;
          E.trace t.env ("fetch #" ^ Stdlib.string_of_int id ^ " " ^ Ui.meth_name meth ^ " " ^ f.Ui.req.Ui.url);
          match !early with
          | Some r -> dispatch t (on r)
          | None -> t.inflight <- t.inflight @ [ Pending { id; key = f.Ui.key; from_load = f.Ui.from_load; meth; path; on } ]

  let start (env : E.t) (prog : ('w, 'a) Ui.program) : ('w, 'a) t =
    let w, fxs = prog.Ui.init () in
    let t = { env; prog; world = ref w; queue = Stdlib.Queue.create (); draining = true; subs = []; inflight = []; rd = None } in
    t.rd <- Some (Rd.mount (E.root env) (fun a -> dispatch t a));
    Stdlib.Fun.protect
      ~finally:(fun () -> t.draining <- false)
      (fun () ->
        render t (prog.Ui.view w);
        apply_subs t (prog.Ui.subs w);
        perform_all t fxs);
    drain t;
    t
end
