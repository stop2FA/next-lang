(* [Nl_rt.Bounded]: state bounded by construction. A [Cache] holds at most
   [cap] entries whose weights sum to at most [max_weight], evicting from the recency head (Lru: least
   recently used; Fifo: oldest stored); an entry may expire [ttl_ms] after it was stored. A [Queue] holds at
   most [cap] items and refuses a push when full. No clock is read: every time-dependent operation takes
   [~now], milliseconds on a monotonic clock. Stdlib-only, every Stdlib module named as [Stdlib.X] (the
   inlined [module Nl_rt] shadows Hashtbl, List, ...; [Queue] below shadows Stdlib's), no comment inside a
   definition: each definition is a Rt_inline entry, copied verbatim.

   Cache representation: a table from key to entry, and a queue of (key, tick) in recency order. Each
   (re)queueing of a key gets a fresh tick; a queue item whose tick is not its key's current one is a
   ghost (the key was removed, or requeued later) and is skipped. [compact] drops the ghosts once they
   outnumber the live items, so a run of Lru hits keeps the queue O(length). Preconditions the .nli
   refinements guarantee ([cap] and [max_weight] positive, weights non-negative) are clamped, not
   checked, for a direct OCaml caller. [evict] runs before the new weight is added and tests
   [total > max_weight - w], so no sum overflows even with weights near [max_int]. *)

type stamp = float

type policy = Lru | Fifo [@@warning "-37"]

type added = Stored | Too_heavy [@@warning "-37"]

type pushed = Pushed | Full [@@warning "-37"]

module Cache = struct
  type 'v entry = { v : 'v; w : int; tick : int; stored : float } [@@warning "-69"]

  type ('k, 'v) t = {
    cap : int;
    policy : policy;
    weigh : 'v -> int;
    max_weight : int;
    ttl_ms : int option;
    tbl : ('k, 'v entry) Stdlib.Hashtbl.t;
    order : ('k * int) Stdlib.Queue.t;
    mutable next : int;
    mutable total : int;
  }
  [@@warning "-69"]

  let make ~cap ?(policy = Lru) ?(weight = fun _ -> 1) ?max_weight ?ttl_ms () : ('k, 'v) t =
    let cap = Stdlib.max 1 cap in
    let max_weight = match max_weight with Some m -> Stdlib.max 1 m | None -> cap in
    { cap; policy; weigh = weight; max_weight; ttl_ms; tbl = Stdlib.Hashtbl.create (Stdlib.min cap 64); order = Stdlib.Queue.create (); next = 0; total = 0 }

  let expired (c : ('k, 'v) t) (now : stamp) (e : 'v entry) : bool =
    match c.ttl_ms with None -> false | Some ttl -> now >= e.stored +. Stdlib.float_of_int ttl

  let live (c : ('k, 'v) t) ((k, tick) : 'k * int) : 'v entry option =
    match Stdlib.Hashtbl.find_opt c.tbl k with Some e when e.tick = tick -> Some e | _ -> None

  let compact (c : ('k, 'v) t) : unit =
    if Stdlib.Queue.length c.order > (2 * Stdlib.Hashtbl.length c.tbl) + 16 then begin
      let keep = Stdlib.Queue.create () in
      Stdlib.Queue.iter (fun item -> if Stdlib.Option.is_some (live c item) then Stdlib.Queue.push item keep) c.order;
      Stdlib.Queue.clear c.order;
      Stdlib.Queue.transfer keep c.order
    end

  let enqueue (c : ('k, 'v) t) (k : 'k) (e : 'v entry) : unit =
    c.next <- c.next + 1;
    Stdlib.Hashtbl.replace c.tbl k { e with tick = c.next };
    Stdlib.Queue.push (k, c.next) c.order;
    compact c

  let drop (c : ('k, 'v) t) (k : 'k) : unit =
    match Stdlib.Hashtbl.find_opt c.tbl k with
    | Some e ->
        Stdlib.Hashtbl.remove c.tbl k;
        c.total <- c.total - e.w
    | None -> ()

  let find_opt (c : ('k, 'v) t) ~(now : stamp) (k : 'k) : 'v option =
    match Stdlib.Hashtbl.find_opt c.tbl k with
    | None -> None
    | Some e when expired c now e ->
        drop c k;
        None
    | Some e ->
        if c.policy = Lru then enqueue c k e;
        Some e.v

  let rec drop_expired_head (c : ('k, 'v) t) (now : stamp) : unit =
    match Stdlib.Queue.peek_opt c.order with
    | None -> ()
    | Some ((k, _) as item) -> (
        match live c item with
        | None ->
            ignore (Stdlib.Queue.pop c.order);
            drop_expired_head c now
        | Some e when expired c now e ->
            ignore (Stdlib.Queue.pop c.order);
            drop c k;
            drop_expired_head c now
        | Some _ -> ())

  let rec evict (c : ('k, 'v) t) (keep : 'k) ~(extra : int) ~(w : int) : unit =
    if Stdlib.Hashtbl.length c.tbl + extra > c.cap || c.total > c.max_weight - w then
      match Stdlib.Queue.take_opt c.order with
      | None -> ()
      | Some ((k, _) as item) ->
          (match live c item with
          | None -> ()
          | Some e -> if k = keep then enqueue c k e else drop c k);
          evict c keep ~extra ~w

  let add (c : ('k, 'v) t) ~(now : stamp) (k : 'k) (v : 'v) : added =
    let w = Stdlib.max 0 (c.weigh v) in
    if w > c.max_weight then Too_heavy
    else begin
      drop_expired_head c now;
      (match Stdlib.Hashtbl.find_opt c.tbl k with
      | Some old when c.policy = Fifo ->
          c.total <- c.total - old.w;
          evict c k ~extra:0 ~w;
          (match Stdlib.Hashtbl.find_opt c.tbl k with
          | Some cur -> Stdlib.Hashtbl.replace c.tbl k { cur with v; w; stored = now }
          | None -> ())
      | _ ->
          drop c k;
          evict c k ~extra:1 ~w;
          enqueue c k { v; w; tick = 0; stored = now });
      c.total <- c.total + w;
      Stored
    end

  let remove (c : ('k, 'v) t) (k : 'k) : unit = drop c k

  let length (c : ('k, 'v) t) : int = Stdlib.Hashtbl.length c.tbl

  let weight (c : ('k, 'v) t) : int = c.total

  let sweep (c : ('k, 'v) t) ~(now : stamp) : unit =
    if c.ttl_ms <> None then begin
      Stdlib.Hashtbl.filter_map_inplace
        (fun _ e ->
          if expired c now e then begin
            c.total <- c.total - e.w;
            None
          end
          else Some e)
        c.tbl;
      compact c
    end

  let clear (c : ('k, 'v) t) : unit =
    Stdlib.Hashtbl.reset c.tbl;
    Stdlib.Queue.clear c.order;
    c.total <- 0
end

module Queue = struct
  type 'a t = { limit : int; items : 'a Stdlib.Queue.t } [@@warning "-69"]

  let make ~cap : 'a t = { limit = Stdlib.max 1 cap; items = Stdlib.Queue.create () }

  let push (q : 'a t) (x : 'a) : pushed =
    if Stdlib.Queue.length q.items >= q.limit then Full
    else begin
      Stdlib.Queue.push x q.items;
      Pushed
    end

  let pop_opt (q : 'a t) : 'a option = Stdlib.Queue.take_opt q.items

  let length (q : 'a t) : int = Stdlib.Queue.length q.items
end
