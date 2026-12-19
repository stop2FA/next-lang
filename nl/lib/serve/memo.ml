(* The serve result cache: a content key finds an entry, the input trace of the
   run that produced it validates it. An in-memory memo for every cacheable method and an on-disk
   store for [check]. Every store failure and every unreadable entry is silent: a miss. *)

let sha s = Digestif.SHA256.(to_hex (digest_string s))
let sep = "\x00"

(* ---- compiler identity ---- *)

(* Compiler_id holds the identity, so the served-tree stamp shares it without a cycle. *)
let compiler_id = Compiler_id.id
let disk_ok = Compiler_id.exe_readable

(* ---- the state ---- *)

type entry = { trace : (string * Source.obs) list; result : string; stamp : int }

type t = {
  enabled : bool;
  memo : (string, entry) Hashtbl.t;
  order : (string * int) Queue.t;  (* insertion order; an item is live while its stamp is the entry's *)
  mutable stamp : int;
  mutable hits : int;
  mutable disk_hits : int;
  mutable misses : int;
  mutable uncached : int;
  mutable disk_stores : int;
}

let memo_bound = 1024
let disk_high = 4096
let disk_low = 3072
let evict_every = 256

let enabled t = t.enabled

(* ---- the key ---- *)

let key (_ : t) req =
  let z3 = if Dispatch.refine_affected req then Solver.detected () else "-" in
  let ocamlformat =
    if Dispatch.uses_ocamlformat req then match Lazy.force Emit_file.version with "none" -> "missing" | v -> v else "-"
  in
  sha
    (String.concat sep
       [ compiler_id (); Sys.getcwd (); z3; ocamlformat; Dispatch.method_name req;
         Yojson.Safe.to_string (Dispatch.canonical req) ])

let valid trace = List.for_all (fun (p, o) -> Source.observe p = o) trace

(* ---- the on-disk store ---- *)

let dir () = Filename.concat (Filename.dirname (Cache.dir ())) "serve"
let path k = Filename.concat (dir ()) (k ^ ".json")

let obs_json = Source.obs_json
let obs_of_json = Source.obs_of_json

let entry_json trace result : Yojson.Safe.t =
  `Assoc
    [ ("schema", `Int 2);
      ("trace", `List (List.map (fun (p, o) -> `List [ `String p; obs_json o ]) trace));
      ("result", `String result) ]

let entry_of_json : Yojson.Safe.t -> ((string * Source.obs) list * string) option = function
  | `Assoc [ ("schema", `Int 2); ("trace", `List ps); ("result", `String result) ] ->
      let pair = function `List [ `String p; o ] -> Option.map (fun o -> (p, o)) (obs_of_json o) | _ -> None in
      let pairs = List.filter_map pair ps in
      if List.length pairs = List.length ps then Some (pairs, result) else None
  | _ -> None

let disk_read k = try entry_of_json (Yojson.Safe.from_file (path k)) with _ -> None

let rec mkdir_p d =
  if not (Sys.file_exists d) then begin
    mkdir_p (Filename.dirname d);
    try Sys.mkdir d 0o755 with Sys_error _ -> ()
  end

(* temp file plus rename in the store dir, as [Cache.store] *)
let disk_write k trace result =
  try
    let d = dir () in
    mkdir_p d;
    let tmp = Filename.temp_file ~temp_dir:d "tmp" ".part" in
    try
      Out_channel.with_open_bin tmp (fun oc -> output_string oc (Yojson.Safe.to_string (entry_json trace result)));
      Sys.rename tmp (path k)
    with e -> (try Sys.remove tmp with _ -> ()); raise e
  with _ -> ()

(* above [disk_high] entries, delete the oldest by mtime (then name) down to [disk_low]; also delete
   [*.part] temp files older than an hour (orphans of a crash between write and rename) *)
let part_max_age = 3600.

let evict_disk () =
  try
    let d = dir () in
    let all = Array.to_list (Sys.readdir d) in
    let cutoff = Unix.time () -. part_max_age in
    List.iter
      (fun n ->
        if Filename.check_suffix n ".part" then
          let p = Filename.concat d n in
          try if (Unix.stat p).Unix.st_mtime < cutoff then Sys.remove p with Unix.Unix_error _ | Sys_error _ -> ())
      all;
    let names = List.filter (fun n -> Filename.check_suffix n ".json") all in
    let n = List.length names in
    if n > disk_high then
      let aged =
        List.filter_map
          (fun nm ->
            let p = Filename.concat d nm in
            match Unix.stat p with s -> Some (s.Unix.st_mtime, nm, p) | exception Unix.Unix_error _ -> None)
          names
      in
      List.iteri
        (fun i (_, _, p) -> if i < n - disk_low then try Sys.remove p with Sys_error _ -> ())
        (List.sort compare aged)
  with _ -> ()

let create ~enabled () =
  let t =
    { enabled; memo = Hashtbl.create 64; order = Queue.create (); stamp = 0; hits = 0; disk_hits = 0; misses = 0;
      uncached = 0; disk_stores = 0 }
  in
  if enabled && disk_ok () then evict_disk ();
  t

(* ---- the memo ---- *)

let rec evict_memo t =
  if Hashtbl.length t.memo >= memo_bound then
    match Queue.take_opt t.order with
    | None -> ()
    | Some (k, s) ->
        (match Hashtbl.find_opt t.memo k with Some e when e.stamp = s -> Hashtbl.remove t.memo k | _ -> ());
        evict_memo t

let memo_add t k trace result =
  if not (Hashtbl.mem t.memo k) then evict_memo t;
  t.stamp <- t.stamp + 1;
  Hashtbl.replace t.memo k { trace; result; stamp = t.stamp };
  Queue.add (k, t.stamp) t.order;
  (* a re-stored key leaves a dead item behind; keep the queue proportional to the memo *)
  if Queue.length t.order > 2 * memo_bound then begin
    let live = Queue.create () in
    Queue.iter
      (fun (k, s) -> match Hashtbl.find_opt t.memo k with Some e when e.stamp = s -> Queue.add (k, s) live | _ -> ())
      t.order;
    Queue.clear t.order;
    Queue.transfer live t.order
  end

let is_check = function Dispatch.Check _ -> true | _ -> false

let lookup t req k =
  if not t.enabled then None
  else
    let from_memo =
      match Hashtbl.find_opt t.memo k with
      | Some e when valid e.trace -> Some e.result
      | Some _ -> Hashtbl.remove t.memo k; None
      | None -> None
    in
    match from_memo with
    | Some r -> t.hits <- t.hits + 1; Some r
    | None -> (
        if not (is_check req && disk_ok ()) then None
        else
          match disk_read k with
          | Some (trace, result) when valid trace ->
              t.disk_hits <- t.disk_hits + 1;
              memo_add t k trace result;
              Some result
          | _ -> None)

(* the envelope, parsed: is one of its diagnostics a refine/timeout, or one of its results the
   [audit --refine] form of one ({"audit":"refine","kind":"timeout",..})? *)
let has_timeout result =
  let field d k = List.assoc_opt k d in
  let timeout_diag = function `Assoc d -> field d "code" = Some (`String "refine/timeout") | _ -> false in
  let timeout_result = function
    | `Assoc d -> field d "audit" = Some (`String "refine") && field d "kind" = Some (`String "timeout")
    | _ -> false
  in
  match Yojson.Safe.from_string result with
  | `Assoc kv -> (
      match field kv "diagnostics" with
      | Some (`List ds) ->
          List.exists timeout_diag ds
          || (match field kv "results" with Some (`List rs) -> List.exists timeout_result rs | _ -> false)
      | _ -> true)
  | _ -> true
  | exception _ -> true

let store t req k ~trace ~exit result =
  t.misses <- t.misses + 1;
  if t.enabled && exit <> 3 && (not !State.uncacheable) && not (has_timeout result) then begin
    memo_add t k trace result;
    if is_check req && disk_ok () then begin
      disk_write k trace result;
      t.disk_stores <- t.disk_stores + 1;
      if t.disk_stores mod evict_every = 0 then evict_disk ()
    end
  end

let note_uncached t = t.uncached <- t.uncached + 1

let stats t : Yojson.Safe.t =
  `Assoc
    [ ("hits", `Int t.hits); ("disk_hits", `Int t.disk_hits); ("misses", `Int t.misses); ("uncached", `Int t.uncached);
      ("entries", `Int (Hashtbl.length t.memo)) ]
