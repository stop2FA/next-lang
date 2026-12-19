(* The Web runtime. See nl_rt_web.mli. Stdlib and Eio only: the wrapper owns the
   request framing and writes its own responses. *)

type meth = Get | Head | Post | Put | Patch | Delete | Options | Other of string [@@warning "-37"]

type request = {
  meth : meth;
  target : string;
  host : string;
  path : string list;
  query : (string * string) list;
  headers : (string * string) list;
  body : string;
  empty_segment : bool;
}

type response = { status : int; mime : string; headers : (string * string) list; body : string }
type handler = request -> response
type form_error = Wrong_type | Bad_escape of int [@@warning "-37"]

let header_bound = 65536
let default_max_body = 1_048_576
let default_max_connections = 1024
let default_backlog = 128

(* accessors *)

let method_of (r : request) = r.meth
let host_of (r : request) = r.host
let path_of (r : request) = r.path
let query_of (r : request) = r.query

let header_opt (r : request) name =
  let name = String.lowercase_ascii name in
  List.assoc_opt name r.headers

let header_all (r : request) name =
  let name = String.lowercase_ascii name in
  List.filter_map (fun (k, v) -> if k = name then Some v else None) r.headers

let body_of (r : request) = r.body
let target_of (r : request) = r.target

let to_ui_method_opt = function
  | Get -> Some Nl_rt.Ui.Get
  | Head -> Some Nl_rt.Ui.Head
  | Post -> Some Nl_rt.Ui.Post
  | Put -> Some Nl_rt.Ui.Put
  | Patch -> Some Nl_rt.Ui.Patch
  | Delete -> Some Nl_rt.Ui.Delete
  | Options | Other _ -> None

let status_of (r : response) = r.status
let mime_of (r : response) = r.mime
let headers_of (r : response) = r.headers
let response_body_of (r : response) = r.body

(* responses *)

let make status mime body =
  if status < 200 || status > 599 then Nl_rt.abort (Printf.sprintf "nl: Web: status %d is not in 200..599" status);
  { status; mime; headers = []; body }

let json status body = make status "application/json" body
let text status body = make status "text/plain; charset=utf-8" body
let empty status = make status "" ""
let not_found = text 404 "not found"
let bad_request msg = text 400 msg

(* the first constructor taking a user mime, so the mime gets the with-header value check *)
let respond status mime body =
  if String.exists (fun c -> c = '\r' || c = '\n' || c = '\000') mime then Nl_rt.abort "nl: Web.respond: the mime holds CR, LF or NUL";
  make status mime body

(* RFC 9110 tchar *)
let is_tchar = function
  | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '!' | '#' | '$' | '%' | '&' | '\'' | '*' | '+' | '-' | '.' | '^' | '_' | '`' | '|' | '~' -> true
  | _ -> false

(* the header names the writer owns: never in [headers] (content-type travels as [mime]) *)
let server_owned = [ "content-length"; "transfer-encoding"; "connection" ]

let with_header name value (r : response) =
  let lname = String.lowercase_ascii name in
  if name = "" || not (String.for_all is_tchar name) then Nl_rt.abort "nl: Web.with-header: the header name is not a token";
  if String.exists (fun c -> c = '\r' || c = '\n' || c = '\000') value then
    Nl_rt.abort "nl: Web.with-header: a header value holds CR, LF or NUL";
  if List.mem lname server_owned then
    Nl_rt.abort "nl: Web.with-header: content-length, transfer-encoding and connection are the server's";
  if lname = "content-type" then { r with mime = value } else { r with headers = r.headers @ [ (name, value) ] }

(* parsing *)

let hex c = match c with '0' .. '9' -> Some (Char.code c - 48) | 'a' .. 'f' -> Some (Char.code c - 87) | 'A' .. 'F' -> Some (Char.code c - 55) | _ -> None

let pct_decode ~plus s =
  let n = String.length s in
  let b = Buffer.create n in
  let rec go i =
    if i >= n then Ok (Buffer.contents b)
    else
      match s.[i] with
      | '%' -> (
          if i + 2 >= n then Error i
          else
            match (hex s.[i + 1], hex s.[i + 2]) with
            | Some h, Some l ->
                Buffer.add_char b (Char.chr ((h * 16) + l));
                go (i + 3)
            | _ -> Error i)
      | '+' when plus ->
          Buffer.add_char b ' ';
          go (i + 1)
      | c ->
          Buffer.add_char b c;
          go (i + 1)
  in
  go 0

let host_byte = function 'a' .. 'z' | '0' .. '9' | '.' | '-' | '_' | '~' -> true | _ -> false
let v6_byte = function 'a' .. 'f' | '0' .. '9' | '.' | ':' -> true | _ -> false
(* a host name is non-empty labels of host bytes joined by dots: no empty label anywhere
   (".", "..", "a..b", a leading dot such as ".git"), so host-of never names "." or ".." or a hidden directory under a
   directory of per-host trees. An IPv6 literal holds a colon (every one does), so "[.]" and "[..]" are refused. *)
let name_ok name = name <> "" && String.for_all host_byte name && List.for_all (fun l -> l <> "") (String.split_on_char '.' name)
let v6_ok inner = String.contains inner ':' && String.for_all v6_byte inner

(* the gate checks locally what it promises, not that the request came from the parser *)
let host_opt (r : request) =
  let h = r.host in
  if name_ok h || v6_ok h then Some h else None

let port_ok p = String.for_all (function '0' .. '9' -> true | _ -> false) p

let normalise_host h =
  let h = String.lowercase_ascii (String.trim h) in
  let n = String.length h in
  if n = 0 then None
  else if h.[0] = '[' then
    match String.index_opt h ']' with
    | None -> None
    | Some j ->
        let inner = String.sub h 1 (j - 1) and rest = String.sub h (j + 1) (n - j - 1) in
        let rest_ok = rest = "" || (rest.[0] = ':' && port_ok (String.sub rest 1 (String.length rest - 1))) in
        if v6_ok inner && rest_ok then Some inner else None
  else
    let name, port = match String.index_opt h ':' with Some i -> (String.sub h 0 i, Some (String.sub h (i + 1) (n - i - 1))) | None -> (h, None) in
    let port_ok = match port with None -> true | Some p -> port_ok p in
    (* the fully-qualified spelling is the same host (example.com. = example.com); one dot only *)
    let name = let k = String.length name in if k > 1 && name.[k - 1] = '.' then String.sub name 0 (k - 1) else name in
    if name_ok name && port_ok then Some name else None

let split_on c s = String.split_on_char c s

let decode_segment s =
  match pct_decode ~plus:false s with
  | Error _ -> None
  | Ok d -> if String.contains d '\000' || String.contains d '/' || d = "." || d = ".." then None else Some d

let decode_query q =
  let pieces = List.filter (fun p -> p <> "") (split_on '&' q) in
  let rec go acc = function
    | [] -> Some (List.rev acc)
    | p :: rest -> (
        let k, v = match String.index_opt p '=' with Some i -> (String.sub p 0 i, String.sub p (i + 1) (String.length p - i - 1)) | None -> (p, "") in
        match (pct_decode ~plus:true k, pct_decode ~plus:true v) with
        | Ok k, Ok v when not (String.contains k '\000' || String.contains v '\000') -> go ((k, v) :: acc) rest
        | _ -> None)
  in
  go [] pieces

let parse_target_flag meth target =
  if meth = Options && target = "*" then Some ([], [], false)
  else if target = "" || target.[0] <> '/' then None
  else
    let raw_path, raw_query = match String.index_opt target '?' with Some i -> (String.sub target 0 i, Some (String.sub target (i + 1) (String.length target - i - 1))) | None -> (target, None) in
    let all = split_on '/' raw_path in
    let segs = List.filter (fun s -> s <> "") all in
    (* an empty segment besides the leading one (an interior `//` or a trailing `/`), except the
       root "/" itself; the path drops it, the flag keeps the fact for Route.dispatch *)
    let empty_segment = raw_path <> "/" && List.exists (fun s -> s = "") (List.tl all) in
    let rec decode acc = function [] -> Some (List.rev acc) | s :: rest -> ( match decode_segment s with Some d -> decode (d :: acc) rest | None -> None) in
    match decode [] segs with
    | None -> None
    | Some path -> (
        match raw_query with
        | None -> Some (path, [], empty_segment)
        | Some q -> ( match decode_query q with Some query -> Some (path, query, empty_segment) | None -> None))

let parse_target meth target = Option.map (fun (p, q, _) -> (p, q)) (parse_target_flag meth target)

let parse_request ~meth ~target ~http11 ~headers ~body =
  let headers = List.map (fun (k, v) -> (String.lowercase_ascii k, v)) headers in
  match parse_target_flag meth target with
  | None -> None
  | Some (path, query, empty_segment) -> (
      let host =
        match List.filter (fun (k, _) -> k = "host") headers with
        | [] -> if http11 then None else Some ""
        | [ (_, h) ] -> normalise_host h
        | _ -> None
      in
      match host with Some host -> Some { meth; target; host; path; query; headers; body; empty_segment } | None -> None)

let form_media = "application/x-www-form-urlencoded"

let form (r : request) =
  let media =
    match header_opt r "content-type" with
    | None -> None
    | Some v ->
        let m = match String.index_opt v ';' with Some i -> String.sub v 0 i | None -> v in
        Some (String.lowercase_ascii (String.trim m))
  in
  if media <> Some form_media then Error Wrong_type
  else
    let b = r.body in
    let n = String.length b in
    (* pieces with their byte offsets, so a bad escape names its place in the body *)
    let rec pieces i acc =
      if i > n then List.rev acc
      else
        let j = match String.index_from_opt b i '&' with Some j -> j | None -> n in
        pieces (j + 1) (if j > i then (i, String.sub b i (j - i)) :: acc else acc)
    in
    let rec go acc = function
      | [] -> Ok (List.rev acc)
      | (off, p) :: rest -> (
          let eq = String.index_opt p '=' in
          let k, v, voff = match eq with Some e -> (String.sub p 0 e, String.sub p (e + 1) (String.length p - e - 1), e + 1) | None -> (p, "", String.length p) in
          match pct_decode ~plus:true k with
          | Error i -> Error (Bad_escape (off + i))
          | Ok k -> ( match pct_decode ~plus:true v with Error i -> Error (Bad_escape (off + voff + i)) | Ok v -> go ((k, v) :: acc) rest))
    in
    go [] (pieces 0 [])

let by_host table default =
  let table =
    List.map
      (fun (h, f) ->
        match normalise_host h with
        | Some n -> (n, f)
        | None -> Nl_rt.abort (Printf.sprintf "nl: Web.by-host: %S is not a host" h))
      table
  in
  fun (r : request) -> match List.assoc_opt r.host table with Some f -> f r | None -> default r

(* An arm is a route and its handler; dispatch matches the request against the arms and decodes the
   params from the path, the query and the JSON body. *)

module Rc = Nl_rt.Route_core
module Ru = Nl_rt.Route_ui

type arm = Arm : ('p, 'r, Nl_rt.Req_json.t) Ru.t * (request -> 'p -> 'r) -> arm
type conflict = Same_shape of string * string [@@warning "-37"]

let arm r f = Arm (r, f)
let arm_meth (Arm (r, _)) = r.Ru.meth
let arm_segs (Arm (r, _)) = r.Ru.segs
let arm_label (Arm (r, _)) = Nl_rt.Ui.meth_name r.Ru.meth ^ " " ^ r.Ru.pattern

(* the shape of a pattern: its literals in place, a parameter anywhere (two arms of one method with one shape
   would answer the same requests) *)
let shape segs = List.map (function Rc.Lit l -> Some l | Rc.Param _ -> None) segs

let matches segs path =
  List.length segs = List.length path && List.for_all2 (fun s p -> match s with Rc.Lit l -> l = p | Rc.Param _ -> true) segs path

(* literal before parameter, compared left to right *)
let rank segs = List.map (function Rc.Lit _ -> 1 | Rc.Param _ -> 0) segs

let best arms =
  List.fold_left (fun acc a -> match acc with Some b when compare (rank (arm_segs a)) (rank (arm_segs b)) <= 0 -> acc | _ -> Some a) None arms

let route_error status code text = json status (Rc.error_json code text)

let method_order = [ Nl_rt.Ui.Get; Nl_rt.Ui.Head; Nl_rt.Ui.Post; Nl_rt.Ui.Put; Nl_rt.Ui.Patch; Nl_rt.Ui.Delete ]

(* the Allow header of a path: its arms' methods, HEAD with GET *)
let allow arms =
  let ms = List.map arm_meth arms in
  let has m = List.mem m ms || (m = Nl_rt.Ui.Head && List.mem Nl_rt.Ui.Get ms) in
  String.concat ", " (List.map Nl_rt.Ui.meth_name (List.filter has method_order))

let media_json (r : request) =
  match header_opt r "content-type" with
  | None -> false
  | Some v ->
      let m = match String.index_opt v ';' with Some i -> String.sub v 0 i | None -> v in
      String.lowercase_ascii (String.trim m) = "application/json"

exception Bad_params of string
exception Media

(* the field texts of a request, by wire name: path segments, query values (GET, HEAD, DELETE) or JSON body members
   (POST, PUT, PATCH); a path field also given in the query or the body, a body that is not a JSON object, or a body
   member of the wrong JSON type is Bad_params; a body route without application/json is Media *)
let field_texts (r : ('p, 'r, Nl_rt.Req_json.t) Ru.t) (req : request) =
  let path_wires = List.filter_map (fun ((f : Rc.field), k) -> if k = Ru.Path then Some f.Rc.wire else None) r.Ru.kinds in
  let wire_of n = match List.find_opt (fun ((f : Rc.field), _) -> f.Rc.name = n) r.Ru.kinds with Some (f, _) -> f.Rc.wire | None -> n in
  let path = List.concat (List.map2 (fun s v -> match s with Rc.Param n -> [ (wire_of n, [ v ]) ] | Rc.Lit _ -> []) r.Ru.segs req.path) in
  List.iter (fun (k, _) -> if List.mem k path_wires then raise (Bad_params (k ^ ": in the path and the query"))) req.query;
  let body =
    if not (Ru.body_method r.Ru.meth) then []
    else if not (media_json req) then raise Media
    else
      match Nl_rt.Req_json.json_opt req.body with
      | Some (`Assoc kvs) ->
          List.iter (fun (k, _) -> if List.mem k path_wires then raise (Bad_params (k ^ ": in the path and the body"))) kvs;
          kvs
      | Some _ | None -> raise (Bad_params "body: expected a JSON object")
  in
  let texts ((f : Rc.field), k) =
    let expected () = raise (Bad_params (f.Rc.wire ^ ": expected " ^ f.Rc.shape.Rc.accepts)) in
    let text (j : Yojson.Safe.t) =
      match (f.Rc.shape.Rc.json, j) with
      | Rc.Raw, j -> Yojson.Safe.to_string j
      | Rc.Num, `Int n -> string_of_int n
      | Rc.Num, `Intlit s -> s
      | Rc.Bool, `Bool b -> if b then "true" else "false"
      | Rc.Str, `String s -> s
      | _ -> expected ()
    in
    match k with
    | Ru.Path -> []
    | Ru.Query -> [ (f.Rc.wire, List.filter_map (fun (q, v) -> if q = f.Rc.wire then Some v else None) req.query) ]
    | Ru.Body ->
        let members = List.filter_map (fun (m, v) -> if m = f.Rc.wire then Some v else None) body in
        let vs =
          if f.Rc.is_list then match members with [ `List items ] -> List.map text items | [] -> [] | _ -> expected ()
          else List.map text members
        in
        [ (f.Rc.wire, vs) ]
  in
  path @ List.concat_map texts r.Ru.kinds

let serve_arm (Arm (r, f)) (req : request) =
  match field_texts r req with
  | exception Bad_params m -> route_error 400 Rc.Bad_params m
  | exception Media -> route_error 415 Rc.Unsupported_media "expected Content-Type: application/json"
  | texts -> (
      let get w = match List.assoc_opt w texts with Some l -> l | None -> [] in
      match r.Ru.params.Rc.decode get with
      | Error m -> route_error 400 Rc.Bad_params m
      | Ok p -> json 200 (r.Ru.enc (f req p)))

(* by path first (exact segment count, literals equal), then by method: HEAD takes a HEAD arm, else the GET arm
   (the server drops the body and keeps Content-Length); none of the path's arms has the method: 405 with Allow; no arm
   has the path: 404. OPTIONS and other methods are never routed (405 when the path is known). *)
let handle arms (req : request) =
  (* a dropped empty segment never reaches an arm, so an empty path parameter is not served by a
     shorter sibling shape ("/users//posts" is not "/users/posts") *)
  if req.empty_segment then route_error 404 Rc.No_route "no route"
  else
  let hits = List.filter (fun a -> matches (arm_segs a) req.path) arms in
  if hits = [] then route_error 404 Rc.No_route "no route"
  else
    let wanted =
      match req.meth with
      | Head -> [ Nl_rt.Ui.Head; Nl_rt.Ui.Get ]
      | Get -> [ Nl_rt.Ui.Get ]
      | Post -> [ Nl_rt.Ui.Post ]
      | Put -> [ Nl_rt.Ui.Put ]
      | Patch -> [ Nl_rt.Ui.Patch ]
      | Delete -> [ Nl_rt.Ui.Delete ]
      | Options | Other _ -> []
    in
    match List.find_map (fun m -> best (List.filter (fun a -> arm_meth a = m) hits)) wanted with
    | Some a -> serve_arm a req
    | None -> with_header "Allow" (allow hits) (route_error 405 Rc.Method_not_allowed "method not allowed")

let dispatch (arms : arm list) : (handler, conflict) result =
  let rec conflict = function
    | [] -> None
    | a :: rest -> (
        match List.find_opt (fun b -> arm_meth a = arm_meth b && shape (arm_segs a) = shape (arm_segs b)) rest with
        | Some b -> Some (Same_shape (arm_label a, arm_label b))
        | None -> conflict rest)
  in
  match conflict arms with Some c -> Error c | None -> Ok (handle arms)

(* The wrapper owns the request framing. One loop per connection over a Buf_read bounded at
   header_bound: read the head line by line (CRLF only), validate its bytes, decide the framing from the
   headers, read exactly that body, call the handler, write the reply. The next request starts where the body
   ended. *)

(* a request refused before any handler: answered with the status, then the connection is closed *)
exception Refuse of int

(* EOF inside a head line, a fixed body or a chunked body (a truncated message). The server answers it
   exactly as a [Refuse 400]; the client tells it from a malformed message *)
exception Truncated

(* the client closed between requests *)
exception Idle

let constructor_name e =
  let s = Printexc.exn_slot_name e in
  match String.rindex_opt s '.' with Some i -> String.sub s (i + 1) (String.length s - i - 1) | None -> s

let default_on_error name = prerr_endline ("nl: Web: a handler raised " ^ name)

(* RFC 9110 reason phrases; an unlisted status is written with an empty one (RFC 9112 4) *)
let reason = function
  | 200 -> "OK" | 201 -> "Created" | 202 -> "Accepted" | 203 -> "Non-Authoritative Information" | 204 -> "No Content"
  | 205 -> "Reset Content" | 206 -> "Partial Content" | 300 -> "Multiple Choices" | 301 -> "Moved Permanently"
  | 302 -> "Found" | 303 -> "See Other" | 304 -> "Not Modified" | 307 -> "Temporary Redirect"
  | 308 -> "Permanent Redirect" | 400 -> "Bad Request" | 401 -> "Unauthorized" | 402 -> "Payment Required"
  | 403 -> "Forbidden" | 404 -> "Not Found" | 405 -> "Method Not Allowed" | 406 -> "Not Acceptable"
  | 408 -> "Request Timeout" | 409 -> "Conflict" | 410 -> "Gone" | 411 -> "Length Required"
  | 412 -> "Precondition Failed" | 413 -> "Content Too Large" | 414 -> "URI Too Long" | 415 -> "Unsupported Media Type"
  | 416 -> "Range Not Satisfiable" | 417 -> "Expectation Failed" | 421 -> "Misdirected Request"
  | 422 -> "Unprocessable Content" | 425 -> "Too Early" | 426 -> "Upgrade Required" | 428 -> "Precondition Required"
  | 429 -> "Too Many Requests" | 431 -> "Request Header Fields Too Large" | 451 -> "Unavailable For Legal Reasons"
  | 500 -> "Internal Server Error" | 501 -> "Not Implemented" | 502 -> "Bad Gateway" | 503 -> "Service Unavailable"
  | 504 -> "Gateway Timeout" | 505 -> "HTTP Version Not Supported"
  | _ -> ""

let no_body status = (status >= 100 && status < 200) || status = 204 || status = 304

(* the response bytes: the status line, content-type, the extra headers in order, an exact content-length (none for
   204/304), connection: close when closing; the body unless [head] *)
let render ~head ~close (r : response) =
  let b = Buffer.create (256 + String.length r.body) in
  Printf.bprintf b "HTTP/1.1 %d %s\r\n" r.status (reason r.status);
  let add k v = Printf.bprintf b "%s: %s\r\n" k v in
  if r.mime <> "" then add "content-type" r.mime;
  List.iter (fun (k, v) -> add k v) r.headers;
  if not (no_body r.status) then add "content-length" (string_of_int (String.length r.body));
  if close then add "connection" "close";
  Buffer.add_string b "\r\n";
  if not (head || no_body r.status) then Buffer.add_string b r.body;
  Buffer.contents b

(* the writer's own check: the record is private, so only the constructors build one,
   but a response is re-checked before it is written; a bad one is never put on the wire *)
let header_byte_ok c = c <> '\r' && c <> '\n' && c <> '\000'

let valid_response (r : response) =
  r.status >= 200 && r.status <= 599
  && String.for_all header_byte_ok r.mime
  && List.for_all
       (fun (k, v) ->
         k <> "" && String.for_all is_tchar k && String.for_all header_byte_ok v
         (* a server-owned name would be written twice or contradict the framing *)
         && not (List.mem (String.lowercase_ascii k) ("content-type" :: server_owned)))
       r.headers

let refusal = function 400 -> text 400 "bad request" | 413 -> text 413 "payload too large" | s -> empty s

let piece = 32768

(* one CRLF-terminated line without its CRLF. A bare LF ending it, a CR or NUL inside it is a 400; EOF inside it is
   [Truncated]; EOF before any byte is End_of_file; a line over the Buf_read bound raises Buffer_limit_exceeded *)
let crlf_line ic =
  let s = Eio.Buf_read.take_while (fun c -> c <> '\n') ic in
  (match Eio.Buf_read.char '\n' ic with () -> () | exception End_of_file -> if s = "" then raise End_of_file else raise Truncated);
  let n = String.length s in
  if n = 0 || s.[n - 1] <> '\r' then raise (Refuse 400);
  let s = String.sub s 0 (n - 1) in
  if String.exists (fun c -> c = '\r' || c = '\000') s then raise (Refuse 400);
  s

let is_ows c = c = ' ' || c = '\t'

let rtrim_ows s =
  let rec r j = if j > 0 && is_ows s.[j - 1] then r (j - 1) else j in
  String.sub s 0 (r (String.length s))

let trim_ows s =
  let n = String.length s in
  let rec l i = if i < n && is_ows s.[i] then l (i + 1) else i in
  let rec r j = if j > 0 && is_ows s.[j - 1] then r (j - 1) else j in
  let i = l 0 in
  let j = r n in
  if j <= i then "" else String.sub s i (j - i)

let meth_of_token = function
  | "GET" -> Get
  | "HEAD" -> Head
  | "POST" -> Post
  | "PUT" -> Put
  | "PATCH" -> Patch
  | "DELETE" -> Delete
  | "OPTIONS" -> Options
  | m -> Other m

(* a target byte: visible ASCII or above (never a CTL, a space or DEL) *)
let target_byte c = Char.code c > 0x20 && Char.code c <> 0x7f

(* the bounded line counter [read_head] uses: one [crlf_line], its bytes (CRLF included) added
   to [used]; past header_bound in all a 431 *)
let head_line ~used ic =
  let before = Eio.Buf_read.consumed_bytes ic in
  let l = crlf_line ic in
  used := !used + (Eio.Buf_read.consumed_bytes ic - before);
  if !used > header_bound then raise (Refuse 431);
  l

(* the header field parser [read_head] uses: [name: value] with OWS trimmed *)
let header_field l =
  match String.index_opt l ':' with
  | None -> raise (Refuse 400)
  | Some i ->
      let name = String.sub l 0 i and value = trim_ows (String.sub l (i + 1) (String.length l - i - 1)) in
      (* a name with whitespace (including an obs-fold continuation line) is not a token *)
      if name = "" || not (String.for_all is_tchar name) then raise (Refuse 400);
      if String.exists (fun c -> (Char.code c < 0x20 && c <> '\t') || Char.code c = 0x7f) value then raise (Refuse 400);
      (name, value)

(* the field lines up to the empty line, counted in [used]; EOF first is [Truncated]; more than
   [max_fields] fields (default unbounded: the server's) a 431 *)
let head_fields ?(max_fields = max_int) ~used ic =
  let rec headers n acc =
    match head_line ~used ic with
    | "" -> List.rev acc
    | l -> if n >= max_fields then raise (Refuse 431) else headers (n + 1) (header_field l :: acc)
    | exception End_of_file -> raise Truncated
  in
  headers 0 []

(* the head: (method, target, HTTP/1.1?, headers as received). Bounded at header_bound bytes in all (431); blank lines
   before the request line are skipped (RFC 9112 2.2) and counted; EOF before the request line is [Idle] *)
let read_head ic =
  let used = ref 0 in
  let line () = head_line ~used ic in
  let rec request_line () = match line () with "" -> request_line () | l -> l | exception End_of_file -> raise Idle in
  let rl = request_line () in
  let meth, target, http11 =
    match String.split_on_char ' ' rl with
    | [ m; t; v ] ->
        if m = "" || not (String.for_all is_tchar m) then raise (Refuse 400);
        if t = "" || not (String.for_all target_byte t) then raise (Refuse 400);
        let http11 = match v with "HTTP/1.1" -> true | "HTTP/1.0" -> false | _ -> raise (Refuse 400) in
        (meth_of_token m, t, http11)
    | _ -> raise (Refuse 400)
  in
  (meth, target, http11, head_fields ~used ic)

(* exactly [n] bytes into [b], read in pieces of at most 32 KiB (a single [take] over the bound would raise); EOF
   first is [Truncated] *)
let take_exact ic n b =
  let rec go left =
    if left > 0 then (
      let k = min left piece in
      (match Eio.Buf_read.take k ic with s -> Buffer.add_string b s | exception End_of_file -> raise Truncated);
      go (left - k))
  in
  go n

(* a chunked body (RFC 9112 7.1): chunk-size = 1 to 16 hex digits (leading zeros allowed), then an optional
   ;extension (ignored), CRLF; the data; exactly CRLF. Each chunk and the running total at most [max_body] (413).
   The last chunk (size 0) is followed by trailer lines up to the empty line, at most header_bound bytes in all,
   consumed and dropped. Any malformation is a 400; EOF before the end is [Truncated]. *)
let read_chunked ~max_body ic b =
  let line () = try crlf_line ic with End_of_file -> raise Truncated | Eio.Buf_read.Buffer_limit_exceeded -> raise (Refuse 400) in
  let rec trailers used =
    let before = Eio.Buf_read.consumed_bytes ic in
    let l = line () in
    let used = used + (Eio.Buf_read.consumed_bytes ic - before) in
    if used > header_bound then raise (Refuse 400);
    if l <> "" then trailers used
  in
  let rec chunks total =
    let l = line () in
    (* the size and its extensions in at most 1 KiB (extension bytes do not count toward max_body) *)
    if String.length l > 1024 then raise (Refuse 400);
    (* trailing OWS after the size is tolerated (BWS before a ;extension, and leniently without one); never before it *)
    let size_part = rtrim_ows (match String.index_opt l ';' with Some i -> String.sub l 0 i | None -> l) in
    let n = String.length size_part in
    if n = 0 || n > 16 then raise (Refuse 400);
    let size =
      String.fold_left
        (fun acc c ->
          match hex c with
          | None -> raise (Refuse 400)
          | Some d -> if acc > (max_int - 15) / 16 then max_int else (acc * 16) + d)
        0 size_part
    in
    if size = 0 then trailers 0
    else if size > max_body || total > max_body - size then raise (Refuse 413)
    else (
      take_exact ic size b;
      (match Eio.Buf_read.string "\r\n" ic with () -> () | exception Failure _ -> raise (Refuse 400) | exception End_of_file -> raise Truncated);
      chunks (total + size))
  in
  chunks 0

(* the reader pieces the client half shares, defined above *)
module Wire = struct
  exception Refuse = Refuse
  exception Truncated = Truncated

  let header_bound = header_bound
  let default_max_body = default_max_body
  let is_tchar = is_tchar
  let server_owned = server_owned
  let header_byte_ok = header_byte_ok
  let crlf_line = crlf_line
  let trim_ows = trim_ows
  let rtrim_ows = rtrim_ows
  let head_line = head_line
  let header_field = header_field
  let head_fields = head_fields
  let take_exact = take_exact
  let read_chunked = read_chunked
end

type framing = Empty | Fixed of int | Chunked

let digits s = s <> "" && String.for_all (function '0' .. '9' -> true | _ -> false) s

(* the framing from the headers (names lower-cased): exactly one Content-Length of decimal digits XOR exactly one
   Transfer-Encoding equal to [chunked] (case-insensitively); neither is an empty body; anything else is a 400 *)
let framing_of ~max_body ~meth lower =
  let all k = List.filter_map (fun (n, v) -> if n = k then Some v else None) lower in
  let f =
    match (all "transfer-encoding", all "content-length") with
    | [], [] -> Empty
    | [ t ], [] -> if String.lowercase_ascii t = "chunked" then Chunked else raise (Refuse 400)
    | [], [ l ] ->
        if not (digits l) then raise (Refuse 400)
        else (* more digits than max_int has is max_int: too large below *)
          Fixed (match int_of_string_opt l with Some n -> n | None -> max_int)
    | _ -> raise (Refuse 400)
  in
  (* a method without a body that frames one: refused rather than guessed (RFC 9110 9.3), before the size check *)
  (match (meth, f) with (Get | Head | Delete | Options), (Chunked | Fixed _) when f <> Fixed 0 -> raise (Refuse 400) | _ -> ());
  (match f with Fixed n when n > max_body -> raise (Refuse 413) | _ -> ());
  f

(* set on the fiber running a handler (and the fibers it forks); [Nl_rt.serving] reads it, so an abort
   there raises Nl_rt.Aborted instead of exiting *)
let serving_key : unit Eio.Fiber.key = Eio.Fiber.create_key ()

let () =
  Nl_rt.serving := fun () -> match Eio.Fiber.get serving_key with Some () -> true | None -> false | exception Effect.Unhandled _ -> false

(* Runs [f] with the serving mark set, so an abort inside it raises Nl_rt.Aborted instead of exiting: for an OCaml
   host that serves requests itself; serve_flow uses it too *)
let with_request_boundary f =
  (match Eio.Fiber.get serving_key with
   | _ -> ()
   | exception Effect.Unhandled _ -> invalid_arg "Nl_rt_web.with_request_boundary: not inside an Eio fiber");
  Eio.Fiber.with_binding serving_key () f

(* a contained abort must not leave lock-protected state half-updated for the next request, so an
   [Aborted] raised inside [Mutex.with_lock] or [Mutex.swap_lock] poisons that guard and a later lock of it aborts
   (contained again inside a handler: 500). [Stack_overflow] and [Out_of_memory] poison too:
   the server contains them as 500s, and they can strike part-way through a lock body. Nothing else: the suite's
   "rt: Guard levels" test relocks a guard after [Exit] and after [Lock_order] propagated through it *)
let () =
  (Nl_rt.Guard.poisons := function Nl_rt.Aborted _ | Stack_overflow | Out_of_memory -> true | _ -> false);
  Nl_rt.Guard.on_poisoned := fun msg -> Nl_rt.abort msg

(* Shut the send side if the sink can (a socket), so the client reads EOF after the response *)
let shutdown_send (sink : Eio.Flow.sink_ty Eio.Resource.t) =
  let (Eio.Resource.T (t, ops)) = sink in
  match Eio.Resource.get_opt ops Eio.Flow.Pi.Shutdown with
  | Some (module X) -> ( try X.shutdown t `Send with Eio.Cancel.Cancelled _ as c -> raise c | _ -> ())
  | None -> ()

(* lingering close: after a closing reply, shut the send side, drop what is buffered, then read and drop at
   most header_bound more bytes (or up to EOF), so a TCP peer reads the status before the close rather than a reset.
   Bounded in bytes; there is no timer (a peer that neither sends nor closes holds the fiber: the slowloris gap) *)
let linger ic sink =
  shutdown_send sink;
  Eio.Buf_read.consume ic (Eio.Buf_read.buffered_bytes ic);
  let rec drain left =
    if left > 0 then
      let n = Eio.Buf_read.buffered_bytes ic in
      if n > 0 then (
        let k = min n left in
        Eio.Buf_read.consume ic k;
        drain (left - k))
      else match Eio.Buf_read.ensure ic 1 with () -> drain left | exception (End_of_file | Eio.Io _ | Eio.Buf_read.Buffer_limit_exceeded) -> ()
  in
  drain header_bound

let serve_flow ?(max_body = default_max_body) ?(on_error = default_on_error) ?(test_mark = Nl_rt.under_test) (source : Eio.Flow.source_ty Eio.Resource.t)
    (sink : Eio.Flow.sink_ty Eio.Resource.t) (handler : handler) =
  let ic = Eio.Buf_read.of_flow ~max_size:header_bound source in
  let write ~head ~close r = Eio.Flow.copy_string (render ~head ~close r) sink in
  let note name = try on_error name with Eio.Cancel.Cancelled _ as c -> raise c | _ -> () in
  (* a closing reply: written, then the lingering close *)
  let closing ~head r =
    write ~head ~close:true r;
    linger ic sink
  in
  let rec loop () =
    match read_head ic with
    | exception Idle -> ()
    | exception Refuse s -> closing ~head:false (refusal s)
    | exception Truncated -> closing ~head:false (refusal 400)
    | exception Eio.Buf_read.Buffer_limit_exceeded -> closing ~head:false (refusal 431)
    | meth, target, http11, raw -> (
        let head = meth = Head in
        let lower = List.map (fun (k, v) -> (String.lowercase_ascii k, v)) raw in
        let tokens =
          List.concat_map (fun (k, v) -> if k = "connection" then List.map (fun t -> String.lowercase_ascii (trim_ows t)) (String.split_on_char ',' v) else []) lower
        in
        (* HTTP/1.0 always closes (no keep-alive extension) *)
        let keep = http11 && not (List.mem "close" tokens) in
        let read () =
          match parse_request ~meth ~target ~http11 ~headers:raw ~body:"" with
          | None -> raise (Refuse 400)
          | Some parsed ->
              let b = Buffer.create 1024 in
              (match framing_of ~max_body ~meth lower with
               | Empty -> ()
               | Fixed n -> take_exact ic n b
               | Chunked -> read_chunked ~max_body ic b);
              { parsed with body = Buffer.contents b }
        in
        match read () with
        | exception Refuse s -> closing ~head (refusal s)
        | exception Truncated -> closing ~head (refusal 400)
        | req -> (
            match with_request_boundary (fun () -> handler req) with
            | r when not (valid_response r) ->
                note "Bad-response";
                closing ~head (empty 500)
            | r ->
                write ~head ~close:(not keep) r;
                if keep then loop ()
            | exception (Eio.Cancel.Cancelled _ as e) -> raise e
            | exception Nl_rt.Aborted msg ->
                (* an abort ends the request, not the process (03 §6.2): 500 and close; in a test child the test fails *)
                prerr_endline msg;
                note "Aborted";
                (* the peer may be gone; the test child still sees the abort *)
                (try closing ~head (empty 500) with Eio.Io _ | End_of_file -> ());
                if test_mark () then raise (Nl_rt.Aborted msg)
            | exception e ->
                note (constructor_name e);
                write ~head ~close:(not keep) (empty 500);
                if keep then loop ()))
  in
  try loop () with Eio.Io _ | End_of_file -> ()

(* the accept loop, owned rather than Eio.Net.run_server's (whose accept error escapes run_server and
   ends the process: EMFILE once the open-files limit is reached). A slot of [connections] is taken before each accept;
   [accept_one ~release] accepts one connection and forks its handler, which calls [release] when it ends. When
   [accept_one] raises (anything but a cancellation), the slot is released, [on_error "Accept"] is called, [pause]
   backs off, and the loop goes on. Never returns. *)
let accept_loop ~(connections : Eio.Semaphore.t) ~(on_error : string -> unit) ~(pause : unit -> unit)
    (accept_one : release:(unit -> unit) -> unit) =
  let release () = Eio.Semaphore.release connections in
  let rec go () =
    Eio.Semaphore.acquire connections;
    (match accept_one ~release with
     | () -> ()
     | exception (Eio.Cancel.Cancelled _ as c) ->
         release ();
         raise c
     | exception _ ->
         release ();
         (try on_error "Accept" with Eio.Cancel.Cancelled _ as c -> raise c | _ -> ());
         pause ());
    go ()
  in
  go ()

(* the back-off after a failed accept: 50 ms, so a full fd table is retried about twenty times a second *)
let accept_pause = 0.05

let serve ?max_body ?(on_error = default_on_error) ?(max_connections = default_max_connections) ?(backlog = default_backlog) ~(net : Nl_rt_eio.net) ~clock ~sw ~host ~port handler =
  let socket = Nl_rt_eio.listen ~backlog sw net host port in
  let connections = Eio.Semaphore.make max_connections in
  let connection_error e = try on_error (constructor_name e) with Eio.Cancel.Cancelled _ as c -> raise c | _ -> () in
  accept_loop ~connections ~on_error ~pause:(fun () -> Eio.Time.sleep clock accept_pause) (fun ~release ->
      Eio.Net.accept_fork ~sw socket ~on_error:connection_error (fun flow _peer ->
          Fun.protect ~finally:release (fun () ->
              serve_flow ?max_body ~on_error (flow :> Eio.Flow.source_ty Eio.Resource.t) (flow :> Eio.Flow.sink_ty Eio.Resource.t) handler)))

let serve_env (env : Eio_unix.Stdenv.base) ~host ~port ?max_body ?on_error ?max_connections ?backlog handler =
  Eio.Switch.run @@ fun sw ->
  serve ?max_body ?on_error ?max_connections ~backlog:(Option.value backlog ~default:default_backlog) ~net:(Eio.Stdenv.net env :> Nl_rt_eio.net) ~clock:(Eio.Stdenv.clock env) ~sw ~host ~port handler

let serve_source_sink (source : Nl_rt_eio.source) (sink : Nl_rt_eio.sink) ?max_body ?on_error handler =
  serve_flow ?max_body ?on_error source sink handler

let serve_stdio (env : Eio_unix.Stdenv.base) ?max_body ?on_error handler =
  serve_flow ?max_body ?on_error (Nl_rt_eio.stdin env) (Nl_rt_eio.stdout env) handler
