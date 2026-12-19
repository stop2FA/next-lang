(* The single seam for every source read: overlays (open editor buffers) and input tracing. *)
type obs = Absent | File of string | Dir of string

let sha s = Digestif.SHA256.(to_hex (digest_string s))
let cwd = lazy (Sys.getcwd ())

(* Set when a request's inputs were seen to change under it (a conflicting re-observation, below);
   [State.uncacheable] is this ref (State sits above Source in the dependency order). *)
let uncacheable = ref false

let absolute p = if Filename.is_relative p then Filename.concat (Lazy.force cwd) p else p

(* A path as nl scope keys it: lexical, empty and [.] segments dropped, [..] kept,
   relative or absolute as given. Trust.catch_items names an .nli the same way. *)
let lexical p =
  let abs = String.length p > 0 && p.[0] = '/' in
  let body = String.concat "/" (List.filter (fun s -> s <> "" && s <> ".") (String.split_on_char '/' p)) in
  if abs then "/" ^ body else if body = "" then "." else body

(* The overlay KEY: lexical, [..] collapsed, so every spelling of a buffer is one key. *)
let normalise p =
  let step acc = function
    | "" | "." -> acc
    | ".." -> (match acc with _ :: t -> t | [] -> [])
    | s -> s :: acc
  in
  "/" ^ String.concat "/" (List.rev (List.fold_left step [] (String.split_on_char '/' (absolute p))))

(* The TRACE path: what the kernel resolves for [p] — absolute against the fixed cwd, only [.] and
   empty segments dropped. [..] is kept, since after a symlink it is not lexical; re-observing this
   string on replay makes the kernel resolve it exactly as the run's read did. *)
let trace_path p =
  let segs = List.filter (fun s -> s <> "" && s <> ".") (String.split_on_char '/' (absolute p)) in
  "/" ^ String.concat "/" segs

let overlays : (string, string) Hashtbl.t = Hashtbl.create 16
let set_overlay p text = Hashtbl.replace overlays (normalise p) text
let remove_overlay p = Hashtbl.remove overlays (normalise p)
let is_open p = Hashtbl.mem overlays (normalise p)

(* None outside [tracing]; else (trace path -> (observation, from a read), trace paths in
   first-observation order, reversed). *)
let trace : ((string, obs * bool) Hashtbl.t * string list ref) option ref = ref None

let overlay_names_under d =
  Hashtbl.fold (fun k _ acc -> if k <> d && Filename.dirname k = d then Filename.basename k :: acc else acc) overlays []

let has_overlay_below d =
  let pre = if d = "/" then "/" else d ^ "/" in
  Hashtbl.fold (fun k _ acc -> acc || String.starts_with ~prefix:pre k) overlays false

let readdir_untraced p =
  let d = normalise p in
  let disk = try Sys.readdir p with Sys_error _ when has_overlay_below d -> [||] in
  Array.of_list (List.sort_uniq compare (Array.to_list disk @ overlay_names_under d))

let obs_json : obs -> Yojson.Safe.t = function
  | Absent -> `Null
  | File h -> `Assoc [ ("file", `String h) ]
  | Dir h -> `Assoc [ ("dir", `String h) ]

let obs_of_json : Yojson.Safe.t -> obs option = function
  | `Null -> Some Absent
  | `Assoc [ ("file", `String h) ] -> Some (File h)
  | `Assoc [ ("dir", `String h) ] -> Some (Dir h)
  | _ -> None

let observe p =
  match Hashtbl.find_opt overlays (normalise p) with
  | Some t -> File (sha t)
  | None -> (
      try
        if Sys.file_exists p then
          if Sys.is_directory p then Dir (sha (String.concat "\x00" (Array.to_list (readdir_untraced p))))
          else File (sha (In_channel.with_open_bin p In_channel.input_all))
        else if has_overlay_below (normalise p) then Dir (sha (String.concat "\x00" (Array.to_list (readdir_untraced p))))
        else Absent
      with Sys_error _ -> Absent)

(* One observation of [p] into the current trace. A read's bytes-hash replaces an earlier
   existence/kind observation (the bytes are the content the run used); any other disagreement with
   what is recorded means the input changed during the request: it is poisoned (never stored). *)
let record_with ~read p obs =
  match !trace with
  | None -> ()
  | Some (seen, order) -> (
      let n = trace_path p in
      let o = obs () in
      match Hashtbl.find_opt seen n with
      | None -> Hashtbl.replace seen n (o, read); order := n :: !order
      | Some (o', _) when o' = o -> if read then Hashtbl.replace seen n (o, true)
      | Some (File _, false) when read -> Hashtbl.replace seen n (o, true)
      | Some _ -> uncacheable := true)

let record p = record_with ~read:false p (fun () -> observe p)

(* Record the observation whether [f] returns or raises. *)
let traced p f =
  match f () with
  | v -> record p; v
  | exception e -> record p; raise e

let read p =
  match
    match Hashtbl.find_opt overlays (normalise p) with
    | Some t -> t
    | None -> In_channel.with_open_bin p In_channel.input_all
  with
  | t -> record_with ~read:true p (fun () -> File (sha t)); t
  | exception e -> record p; raise e

let exists p = traced p (fun () -> Hashtbl.mem overlays (normalise p) || Sys.file_exists p)
let is_directory p = traced p (fun () -> if Hashtbl.mem overlays (normalise p) then false else Sys.is_directory p)
let readdir p = traced p (fun () -> readdir_untraced p)

let tracing f =
  let saved = !trace in
  let seen = Hashtbl.create 16 and order = ref [] in
  trace := Some (seen, order);
  match f () with
  | v -> trace := saved; (v, List.rev_map (fun n -> (n, fst (Hashtbl.find seen n))) !order)
  | exception e -> trace := saved; raise e
