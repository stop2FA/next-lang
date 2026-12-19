(* [Nl_rt.Ui]: the pure algebra of a UI program. Effects and
   subscriptions are data the runtime (ui_runtime.ml) interprets; slots are keyed request states; nodes are
   the tree the renderer (ui_render.ml) reconciles. Stdlib-only, every Stdlib module named as [Stdlib.X]
   (the inlined [module Nl_rt] shadows List, String, Option, ...), no comment inside a definition: each
   definition is a Rt_inline entry, copied verbatim. The three values that share a name with a type (request,
   fetch, attr) carry [@@warning "-32"]: a reference to the name inlines the type and the value together
   (Rt_inline.entries_of), so the value may be unused there. [to_html] prints no value on a select: HTML has no
   such attribute, its options' [selected] carry it. *)

(* a time is milliseconds since the epoch, as the browser's clock gives them *)

type now = float

let elapsed_ms (later : now) (earlier : now) : int =
  let d = later -. earlier in
  if Stdlib.Float.is_nan d || d <= 0. then 0 else if d >= 2147483647. then 2147483647 else Stdlib.Float.to_int d

let now_to_string (t : now) : string =
  let t = if Stdlib.Float.is_nan t then 0. else Stdlib.Float.max (-8.64e15) (Stdlib.Float.min 8.64e15 t) in
  let days = Stdlib.Float.to_int (Stdlib.floor (t /. 86400000.)) in
  let ms = Stdlib.Float.to_int (Stdlib.floor (t -. (Stdlib.Float.of_int days *. 86400000.))) in
  let z = days + 719468 in
  let era = (if z >= 0 then z else z - 146096) / 146097 in
  let doe = z - (era * 146097) in
  let yoe = (doe - (doe / 1460) + (doe / 36524) - (doe / 146096)) / 365 in
  let doy = doe - ((365 * yoe) + (yoe / 4) - (yoe / 100)) in
  let mp = ((5 * doy) + 2) / 153 in
  let d = doy - (((153 * mp) + 2) / 5) + 1 in
  let m = if mp < 10 then mp + 3 else mp - 9 in
  let y = yoe + (era * 400) + (if m <= 2 then 1 else 0) in
  Stdlib.Printf.sprintf "%04d-%02d-%02dT%02d:%02d:%02d.%03dZ" y m d (ms / 3600000) (ms / 60000 mod 60) (ms / 1000 mod 60)
    (ms mod 1000)

let to_stamp (t : now) : float = t

let instant (t : now) : Wide.t = let u = t *. 1000. in if Stdlib.Float.is_finite u && Stdlib.Float.abs u < 4611686018427387904. then Wide.of_float_floor u else Wide.zero

(* a browser zone's offset: Intl's longOffset name, GMT, GMT+HH:MM or GMT-HH:MM:SS, as seconds
   east; None for anything else *)

let parse_gmt_offset (s : string) : int option =
  let n = Stdlib.String.length s in
  let digit i = let c = Stdlib.String.get s i in if c >= '0' && c <= '9' then Some (Stdlib.Char.code c - 48) else None in
  let two i = match (digit i, digit (i + 1)) with Some a, Some b -> Some ((a * 10) + b) | _ -> None in
  if n < 3 || Stdlib.String.sub s 0 3 <> "GMT" then None
  else if n = 3 then Some 0
  else
    let sign = match Stdlib.String.get s 3 with '+' -> 1 | '-' -> -1 | _ -> 0 in
    if sign = 0 || (n <> 9 && n <> 12) || Stdlib.String.get s 6 <> ':' || (n = 12 && Stdlib.String.get s 9 <> ':') then None
    else
      match (two 4, two 7, if n = 12 then two 10 else Some 0) with
      | Some h, Some m, Some sec when h <= 23 && m <= 59 && sec <= 59 -> Some (sign * ((h * 3600) + (m * 60) + sec))
      | _ -> None

(* requests and responses *)

type meth = Get | Head | Post | Put | Patch | Delete [@@warning "-37"]

let meth_name (m : meth) : string =
  match m with Get -> "GET" | Head -> "HEAD" | Post -> "POST" | Put -> "PUT" | Patch -> "PATCH" | Delete -> "DELETE"

type request = { meth : meth; url : string; headers : (string * string) list; body : string option; timeout_ms : int } [@@warning "-69"]

let request (url : string) : request = { meth = Get; url; headers = []; body = None; timeout_ms = 30000 }
[@@warning "-32"]

let with_method (m : meth) (r : request) : request = { r with meth = m }

let with_header (name : string) (v : string) (r : request) : request = { r with headers = r.headers @ [ (name, v) ] }

let with_body (b : string) (r : request) : request = { r with body = Some b }

let with_timeout_ms (ms : int) (r : request) : request = { r with timeout_ms = ms }

type response = { status : int; headers : (string * string) list; body : string } [@@warning "-69"]

let status_of (r : response) : int = r.status

let body_of (r : response) : string = r.body

let headers_of (r : response) : (string * string) list = r.headers

let header_opt (r : response) (name : string) : string option =
  let n = Stdlib.String.lowercase_ascii name in
  Stdlib.List.find_map (fun (k, v) -> if Stdlib.String.lowercase_ascii k = n then Some v else None) r.headers

let make_response (status : int) (headers : (string * string) list) (body : string) : response = { status; headers; body }

type error = Offline | Network of string | Lost of string | Timeout of int | Decode of string | In_doubt of error [@@warning "-37"]

type reply = Reply of response | Reply_refused of error | Reply_unknown of error [@@warning "-37"]

let outcome_of_reply (r : reply) : (response, error) Outcome.t =
  match r with Reply v -> Outcome.Done v | Reply_refused e -> Outcome.Refused e | Reply_unknown e -> Outcome.Unknown e

let reply_of_outcome (o : (response, error) Outcome.t) : reply =
  match o with Outcome.Done v -> Reply v | Outcome.Refused e -> Reply_refused e | Outcome.Unknown e -> Reply_unknown e

type failure = Rejected of string | Timed_out | Body_lost of string [@@warning "-37"]

let classify (req : request) ~(online : bool) (res : (response, failure) result) : reply =
  let safe = req.meth = Get || req.meth = Head in
  let fail e = if safe then Reply_refused e else Reply_unknown e in
  match res with
  | _ when not online -> Reply_refused Offline
  | Ok r -> Reply r
  | Error (Rejected m) -> fail (Network m)
  | Error Timed_out -> fail (Timeout req.timeout_ms)
  | Error (Body_lost m) -> Reply_unknown (Lost m)

(* keyed slots and effects *)

type ('k, 'r) slot = Idle | Loading of 'k * 'r option | Ready of 'k * 'r | Failed of 'k * error * 'r option [@@warning "-37"]

type ('k, 'a) fetch = { key : 'k; supersedes : 'k option; from_load : bool; req : request; on : reply -> 'a } [@@warning "-69"]

type 'a fx =
  | Fx_none
  | Fx_batch of 'a fx list
  | Fx_delay of int * 'a
  | Fx_storage_set of string * string
  | Fx_storage_remove of string
  | Fx_replace_url of string
  | Fx_navigate of string
  | Fx_focus of string
  | Fx_log of string
  | Fx_fetch : ('k, 'a) fetch -> 'a fx
[@@warning "-37"]

let none : 'a fx = Fx_none

let batch (l : 'a fx list) : 'a fx = Fx_batch l

let rec map_fx : type a b. (a -> b) -> a fx -> b fx =
 fun f fx ->
  match fx with
  | Fx_none -> Fx_none
  | Fx_batch l -> Fx_batch (Stdlib.List.map (map_fx f) l)
  | Fx_delay (ms, a) -> Fx_delay (ms, f a)
  | Fx_storage_set (k, v) -> Fx_storage_set (k, v)
  | Fx_storage_remove k -> Fx_storage_remove k
  | Fx_replace_url u -> Fx_replace_url u
  | Fx_navigate u -> Fx_navigate u
  | Fx_focus i -> Fx_focus i
  | Fx_log s -> Fx_log s
  | Fx_fetch c -> Fx_fetch { c with on = (fun r -> f (c.on r)) }

let delay (ms : int) (a : 'a) : 'a fx = Fx_delay (ms, a)

let storage_set (k : string) (v : string) : 'a fx = Fx_storage_set (k, v)

let storage_remove (k : string) : 'a fx = Fx_storage_remove k

let replace_url (u : string) : 'a fx = Fx_replace_url u

let navigate (u : string) : 'a fx = Fx_navigate u

let focus (id : string) : 'a fx = Fx_focus id

let log (s : string) : 'a fx = Fx_log s

let fetch (k : 'k) (req : request) (on : 'k -> (response, error) Outcome.t -> 'a) : 'a fx =
  Fx_fetch { key = k; supersedes = None; from_load = false; req; on = (fun r -> on k (outcome_of_reply r)) }
[@@warning "-32"]

let ready_opt (s : ('k, 'r) slot) : 'r option =
  match s with Idle -> None | Loading (_, p) -> p | Ready (_, r) -> Some r | Failed (_, _, p) -> p

let is_loading (s : ('k, 'r) slot) : bool = match s with Loading _ -> true | Idle | Ready _ | Failed _ -> false

let reset (_ : ('k, 'r) slot) : ('k, 'r) slot = Idle

let load (slot : ('k, 'r) slot) (k : 'k) (req : request) (on : 'k -> (response, error) Outcome.t -> 'a) : ('k, 'r) slot * 'a fx =
  match slot with
  | Loading (k', _) when Stdlib.compare k' k = 0 -> (slot, Fx_none)
  | _ ->
      let supersedes = match slot with Loading (k', _) -> Some k' | Idle | Ready _ | Failed _ -> None in
      (Loading (k, ready_opt slot), Fx_fetch { key = k; supersedes; from_load = true; req; on = (fun r -> on k (outcome_of_reply r)) })

let settle (slot : ('k, 'r) slot) (k : 'k) (o : (response, error) Outcome.t) (decode : response -> ('r, string) result) : ('k, 'r) slot =
  match slot with
  | Loading (k', prev) when Stdlib.compare k' k = 0 -> (
      match o with
      | Outcome.Done resp -> ( match decode resp with Ok r -> Ready (k, r) | Error m -> Failed (k, Decode m, prev))
      | Outcome.Refused e -> Failed (k, e, prev)
      | Outcome.Unknown e -> Failed (k, In_doubt e, prev))
  | Idle | Loading _ | Ready _ | Failed _ -> slot

(* subscriptions *)

type 'a sub =
  | Every of int * (now -> 'a)
  | On_hash of (string -> 'a)
  | On_key of (string -> 'a)
  | On_visibility of (bool -> 'a)
  | On_storage of string * (string option -> 'a)
  | On_online of (bool -> 'a)
[@@warning "-37"]

let every (ms : int) (f : now -> 'a) : 'a sub = Every (ms, f)

let on_hash (f : string -> 'a) : 'a sub = On_hash f

let on_key (f : string -> 'a) : 'a sub = On_key f

let on_visibility (f : bool -> 'a) : 'a sub = On_visibility f

let on_storage (k : string) (f : string option -> 'a) : 'a sub = On_storage (k, f)

let on_online (f : bool -> 'a) : 'a sub = On_online f

let sub_key (s : 'a sub) : string =
  match s with
  | Every (ms, _) -> "every:" ^ Stdlib.string_of_int ms
  | On_hash _ -> "hash"
  | On_key _ -> "key"
  | On_visibility _ -> "visibility"
  | On_storage (k, _) -> "storage:" ^ k
  | On_online _ -> "online"

let sub_diff (old : (string * 'a sub) list) (subs : 'a sub list) : (string * 'a sub) list * string list * (string * 'a sub) list =
  let fresh =
    Stdlib.List.rev
      (Stdlib.List.fold_left
         (fun acc s ->
           let k = sub_key s in
           if Stdlib.List.mem_assoc k acc then Stdlib.List.map (fun (k', s') -> if k' = k then (k', s) else (k', s')) acc
           else (k, s) :: acc)
         [] subs)
  in
  let started = Stdlib.List.filter (fun (k, _) -> not (Stdlib.List.mem_assoc k old)) fresh in
  let stopped = Stdlib.List.filter_map (fun (k, _) -> if Stdlib.List.mem_assoc k fresh then None else Some k) old in
  let kept = Stdlib.List.filter (fun (k, _) -> Stdlib.List.mem_assoc k old) fresh in
  (started, stopped, kept)

(* nodes, attributes, handlers *)

type form = (string * string) list

let field_opt (f : form) (name : string) : string option = Stdlib.List.assoc_opt name f

type 'a handler =
  | H_click of 'a
  | H_input of (string -> 'a)
  | H_change of (string -> 'a)
  | H_submit of (form -> 'a)
  | H_key_down of (string -> 'a)
[@@warning "-37"]

type prop = P_value of string | P_checked of bool | P_disabled of bool | P_selected of bool [@@warning "-37"]

type 'a attr = A_attr of string * string | A_prop of prop | A_on of 'a handler [@@warning "-37"]

type 'a node = N_el of string * 'a attr list * 'a node list | N_text of string | N_html of string | N_keyed of string * 'a node
[@@warning "-37"]

let el (tag : string) (attrs : 'a attr list) (kids : 'a node list) : 'a node = N_el (tag, attrs, kids)

let text (s : string) : 'a node = N_text s

let html (s : string) : 'a node = N_html s

let keyed (k : string) (n : 'a node) : 'a node = N_keyed (k, n)

let attr (name : string) (v : string) : 'a attr = A_attr (name, v)
[@@warning "-32"]

let data (name : string) (v : string) : 'a attr = A_attr ("data-" ^ name, v)

let class_ (c : string) : 'a attr = A_attr ("class", c)

let id (i : string) : 'a attr = A_attr ("id", i)

let href (u : string) : 'a attr = A_attr ("href", u)

let src (u : string) : 'a attr = A_attr ("src", u)

let value (v : string) : 'a attr = A_prop (P_value v)

let checked (b : bool) : 'a attr = A_prop (P_checked b)

let disabled (b : bool) : 'a attr = A_prop (P_disabled b)

let selected (b : bool) : 'a attr = A_prop (P_selected b)

let select (attrs : 'a attr list) (placeholder : string) (options : (string * string) list) (current : string option) : 'a node =
  let rec first i l = match (l, current) with (v, _) :: rest, Some c when c <> "" -> if v = c then Some i else first (i + 1) rest | _ -> None in
  let hit = first 0 options in
  let opt i (v, label) = N_el ("option", [ A_prop (P_value v); A_prop (P_selected (hit = Some i)) ], [ N_text label ]) in
  let v = match (hit, current) with Some _, Some c -> c | _ -> "" in
  N_el
    ( "select",
      attrs @ [ A_prop (P_value v) ],
      N_el ("option", [ A_prop (P_value ""); A_prop (P_selected (hit = None)); A_prop (P_disabled true) ], [ N_text placeholder ])
      :: Stdlib.List.mapi opt options )

let on_click (a : 'a) : 'a attr = A_on (H_click a)

let on_input (f : string -> 'a) : 'a attr = A_on (H_input f)

let on_change (f : string -> 'a) : 'a attr = A_on (H_change f)

let on_submit (f : form -> 'a) : 'a attr = A_on (H_submit f)

let on_key_down (f : string -> 'a) : 'a attr = A_on (H_key_down f)

let escape_html (s : string) : string =
  let b = Stdlib.Buffer.create (Stdlib.String.length s) in
  Stdlib.String.iter
    (fun c ->
      match c with
      | '&' -> Stdlib.Buffer.add_string b "&amp;"
      | '<' -> Stdlib.Buffer.add_string b "&lt;"
      | '>' -> Stdlib.Buffer.add_string b "&gt;"
      | '"' -> Stdlib.Buffer.add_string b "&quot;"
      | '\'' -> Stdlib.Buffer.add_string b "&#39;"
      | c -> Stdlib.Buffer.add_char b c)
    s;
  Stdlib.Buffer.contents b

let void_element (tag : string) : bool = Stdlib.List.mem tag [ "area"; "br"; "col"; "hr"; "img"; "input"; "source"; "track"; "wbr" ]

let to_html (n : 'a node) : string =
  let b = Stdlib.Buffer.create 256 in
  let pair k v = Stdlib.Buffer.add_string b (" " ^ k ^ "=\"" ^ escape_html v ^ "\"") in
  let same_prop (p : prop) (q : prop) : bool =
    match (p, q) with
    | P_value _, P_value _ | P_checked _, P_checked _ | P_disabled _, P_disabled _ | P_selected _, P_selected _ -> true
    | (P_value _ | P_checked _ | P_disabled _ | P_selected _), _ -> false
  in
  let add_attrs (tag : string) (attrs : 'a attr list) =
    let kvs, ps =
      Stdlib.List.fold_left
        (fun (kvs, ps) a ->
          match a with
          | A_attr (k, v) -> ((if Stdlib.List.mem_assoc k kvs then Stdlib.List.map (fun (k', v') -> if k' = k then (k, v) else (k', v')) kvs else kvs @ [ (k, v) ]), ps)
          | A_prop p -> (kvs, if Stdlib.List.exists (same_prop p) ps then Stdlib.List.map (fun q -> if same_prop p q then p else q) ps else ps @ [ p ])
          | A_on _ -> (kvs, ps))
        ([], []) attrs
    in
    Stdlib.List.iter (fun (k, v) -> pair k v) kvs;
    Stdlib.List.iter
      (fun p ->
        match p with
        | P_value v -> if tag <> "select" then pair "value" v
        | P_checked true -> Stdlib.Buffer.add_string b " checked"
        | P_disabled true -> Stdlib.Buffer.add_string b " disabled"
        | P_selected true -> Stdlib.Buffer.add_string b " selected"
        | P_checked false | P_disabled false | P_selected false -> ())
      ps
  in
  let rec go (stack : (string, 'a node) Stdlib.Either.t list) =
    match stack with
    | [] -> ()
    | Stdlib.Either.Left tag :: rest ->
        Stdlib.Buffer.add_string b ("</" ^ tag ^ ">");
        go rest
    | Stdlib.Either.Right (N_text s) :: rest ->
        Stdlib.Buffer.add_string b (escape_html s);
        go rest
    | Stdlib.Either.Right (N_html s) :: rest ->
        Stdlib.Buffer.add_string b ("<span>" ^ s ^ "</span>");
        go rest
    | Stdlib.Either.Right (N_keyed (_, k)) :: rest -> go (Stdlib.Either.Right k :: rest)
    | Stdlib.Either.Right (N_el (tag, attrs, kids)) :: rest ->
        Stdlib.Buffer.add_string b ("<" ^ tag);
        add_attrs tag attrs;
        Stdlib.Buffer.add_char b '>';
        if void_element tag then go rest
        else go (Stdlib.List.rev_append (Stdlib.List.rev_map (fun k -> Stdlib.Either.Right k) kids) (Stdlib.Either.Left tag :: rest))
  in
  go [ Stdlib.Either.Right n ];
  Stdlib.Buffer.contents b

(* the program *)

type ('w, 'a) program = {
  init : unit -> 'w * 'a fx list;
  update : 'w -> 'a -> 'w * 'a fx list;
  view : 'w -> 'a node;
  subs : 'w -> 'a sub list;
}
[@@warning "-69"]

let make ~(init : unit -> 'w * 'a fx list) ~(update : 'w -> 'a -> 'w * 'a fx list) ~(view : 'w -> 'a node) ~(subs : 'w -> 'a sub list) : ('w, 'a) program =
  { init; update; view; subs }

let step (p : ('w, 'a) program) (w : 'w) (a : 'a) : 'w * 'a fx list = p.update w a
