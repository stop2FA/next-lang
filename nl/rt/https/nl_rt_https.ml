(* the outbound HTTPS client half. See nl_rt_https.mli for the contract. *)

module Wire = Nl_rt_web.Wire

(* ---------- origins ---------- *)

(* [quotas]: every quota [with_quota] added, oldest first; a send spends them in this order (a callee
   re-quota adds one, so it cannot escape the caller's budget) *)
type origin = { host : string; port : int; dn : [ `host ] Domain_name.t; quotas : (Nl_rt.Quota.t * int) list }

let origin_result s =
  match Https_origin.parse s with
  | Error e -> Error e
  | Ok (host, port) -> (
      match Result.bind (Domain_name.of_string host) Domain_name.host with
      | Ok dn -> Ok { host; port; dn; quotas = [] }
      | Error _ -> Error "host: not a host name")

let origin_lit s = match origin_result s with Ok o -> o | Error e -> Nl_rt.abort ("nl: Https.origin: " ^ e)
let origin_opt s = Result.to_option (origin_result s)

let with_quota o q n =
  if n <= 0 then Nl_rt.abort "nl: Https.with-quota: the cost must be positive";
  { o with quotas = o.quotas @ [ (q, n) ] }

let host_of o = o.host
let port_of o = o.port

(* ---------- requests ---------- *)

type meth = Get | Head | Post

type request = {
  meth : meth;
  origin : origin;
  path : string;  (** encoded, starting with [/] *)
  query : (string * string) list;  (** encoded pairs, reversed *)
  ua : string;
  ctype : string option;
  headers : (string * string) list;  (** plain headers, reversed *)
  secrets : (string * string * string) list;  (** name, prefix, secret; reversed *)
  body : string;
  max_body : int;
  timeout_us : int;
  bad : string option;  (** the first builder refusal, a [Malformed] category *)
  raw_target : string option;
      (** [get_url_opt]: the URL's [Uri.path_and_query], sent as is in place of [path] and [query] (then
          [path] is its part before [?], for error texts only) *)
}

let max_body_limit = 67108864
let default_timeout_us = 30_000_000

let make meth origin segs body ctype =
  let seg_bad s = s = "" || s = "." || s = ".." || String.contains s '/' || String.contains s '\\' in
  let bad = if List.exists seg_bad segs then Some "path" else None in
  { meth; origin; path = "/" ^ String.concat "/" (List.map Nl_rt.Url.percent_encode segs); query = []; ua = "nl-http/1";
    ctype; headers = []; secrets = []; body; max_body = Wire.default_max_body; timeout_us = default_timeout_us; bad; raw_target = None }

let get o segs = make Get o segs "" None
let head o segs = make Head o segs "" None
let post o segs ~content_type body = make Post o segs body (Some content_type)

let with_param k v r = { r with query = (Nl_rt.Url.percent_encode k, Nl_rt.Url.percent_encode v) :: r.query }

(* the names the client writes itself, and the credential names only a secret header may carry: the tables
   Https_check reads too (https_origin.ml) *)
let owned_always = Https_origin.owned_plain
let credential = Https_origin.credential_names

let refuse r what = match r.bad with Some _ -> r | None -> { r with bad = Some what }
let name_ok n = n <> "" && String.for_all Wire.is_tchar n

let with_header name v r =
  let n = String.lowercase_ascii name in
  if (not (name_ok n)) || List.mem n owned_always || List.mem n credential then refuse r "header"
  else if n = "content-type" then { r with ctype = Some v }
  else if n = "user-agent" then { r with ua = v }
  else { r with headers = (n, v) :: r.headers }

(* a credential name carries one field: a later secret of that name replaces every earlier one *)
let add_secret n p s r =
  let others = if List.mem n credential then List.filter (fun (k, _, _) -> k <> n) r.secrets else r.secrets in
  { r with secrets = (n, p, s) :: others }

let with_secret_header name s r =
  let n = String.lowercase_ascii name in
  if (not (name_ok n)) || List.mem n owned_always || List.mem n Https_origin.plain_only then refuse r "header"
  else add_secret n "" s r

let with_bearer s r = add_secret "authorization" "Bearer " s r

let with_max_body n r =
  if n < 1 || n > max_body_limit then Nl_rt.abort "nl: Https.with-max-body: the cap must be in 1..67108864";
  { r with max_body = n }

let with_timeout d r = { r with timeout_us = Nl_rt.Wide.to_int d }

let meth_string = function Get -> "GET" | Head -> "HEAD" | Post -> "POST"

let target r =
  let base, sep = match r.raw_target with Some t -> (t, if String.contains t '?' then "&" else "?") | None -> (r.path, "?") in
  match List.rev r.query with [] -> base | q -> base ^ sep ^ String.concat "&" (List.map (fun (k, v) -> k ^ "=" ^ v) q)

(* the authority of [scheme://authority...], up to the first [/], [?] or [#]; [None] without [://] *)
let authority_of s =
  let rec find i = if i + 3 > String.length s then None else if String.sub s i 3 = "://" then Some i else find (i + 1) in
  match find 0 with
  | None -> None
  | Some i ->
      let rest = String.sub s (i + 3) (String.length s - i - 3) in
      let n = String.length rest in
      let rec stop j = if j >= n || rest.[j] = '/' || rest.[j] = '?' || rest.[j] = '#' then j else stop (j + 1) in
      Some (String.sub rest 0 (stop 0))

(* a GET of a run-time https URL. A control byte or DEL anywhere is [None] before Uri sees the
   string; then the scheme, userinfo, fragment, host (Https_origin.host_ok, then Domain_name.host) and port rules;
   the target is Uri.path_and_query, ["/"] when empty, [None] when it does not start with [/] ([:8a/x], [:-1/],
   [:443:1/x], [a\@b]) *)
let get_url_opt s =
  if String.exists (fun c -> Char.code c < 0x20 || Char.code c = 0x7f) s then None
  else
    match
      let u = Uri.of_string s in
      (u, Uri.scheme u, Uri.userinfo u, Uri.fragment u, Uri.host u, Uri.port u, Uri.path_and_query u)
    with
    | exception (Invalid_argument _ | Failure _ | Not_found) -> None
    (* an authority holding [:] with no port Uri reads ([a.example.com:/x], a port past an int) is never
       the default 443 *)
    | _, _, _, _, _, None, _ when (match authority_of s with Some a -> String.contains a ':' | None -> false) -> None
    | _, Some sc, None, None, Some h, port, pq when String.lowercase_ascii sc = "https" -> (
        let port = Option.value ~default:443 port in
        let pq = if pq = "" then "/" else pq in
        if port < 1 || port > 65535 || pq.[0] <> '/' then None
        else
          match Https_origin.host_ok h with
          | Error _ -> None
          | Ok host -> (
              match Result.bind (Domain_name.of_string host) Domain_name.host with
              | Error _ -> None
              | Ok dn ->
                  let path = match String.index_opt pq '?' with Some i -> String.sub pq 0 i | None -> pq in
                  Some { (get { host; port; dn; quotas = [] } []) with path; raw_target = Some pq }))
    | _ -> None

let test_request_line r = meth_string r.meth ^ " " ^ target r ^ " HTTP/1.1"
let host_header o = if o.port = 443 then o.host else o.host ^ ":" ^ string_of_int o.port

(* the plain fields in send order (values are not secret) *)
let plain_fields r =
  [ ("host", host_header r.origin); ("user-agent", r.ua); ("accept-encoding", "identity"); ("connection", "close") ]
  @ (if r.meth = Post then [ ("content-length", string_of_int (String.length r.body)) ] else [])
  @ (match r.ctype with Some c -> [ ("content-type", c) ] | None -> [])
  @ List.rev r.headers

let secret_fields r = List.rev_map (fun (n, p, s) -> (n, p ^ Nl_rt.Secret.reveal s)) r.secrets
let test_header_names r = List.map fst (plain_fields r) @ List.rev_map (fun (n, _, _) -> n) r.secrets

let request_bytes r =
  let b = Buffer.create 256 in
  Buffer.add_string b (test_request_line r);
  Buffer.add_string b "\r\n";
  List.iter
    (fun (n, v) ->
      Buffer.add_string b n;
      Buffer.add_string b ": ";
      Buffer.add_string b v;
      Buffer.add_string b "\r\n")
    (plain_fields r @ secret_fields r);
  Buffer.add_string b "\r\n";
  if r.meth = Post then Buffer.add_string b r.body;
  Buffer.contents b

(* the request's own refusal, checked before anything happens: a builder refusal, then a value byte *)
let request_refusal r =
  let target_byte_ok c = Char.code c > 0x20 && Char.code c <> 0x7f in
  match r.bad with
  | Some w -> Some w
  | None when not (String.for_all target_byte_ok (target r)) -> Some "path"
  | None ->
      (* the server's field-value rule (Nl_rt_web.Wire header_field): no control byte but tab, no DEL *)
      let value_byte_ok c = (Char.code c >= 0x20 || c = '\t') && Char.code c <> 0x7f in
      let ok (_, v) = String.for_all value_byte_ok v in
      if List.for_all ok (plain_fields r) && List.for_all (fun (_, p, s) -> ok ((), p ^ s)) r.secrets then None
      else Some "header"

(* ---------- responses ---------- *)

type response = { status : int; headers : (string * string) list; body : string }

let status_of (r : response) = r.status

let header_all (r : response) name =
  let n = String.lowercase_ascii name in
  List.filter_map (fun (k, v) -> if k = n then Some v else None) r.headers

let header_opt r name = match header_all r name with v :: _ -> Some v | [] -> None
let body_of (r : response) = r.body
(* the prelude refines the status to 100..599; the check here is defence in depth *)
let test_response status body =
  if status < 100 || status > 599 then Nl_rt.abort "nl: Https.Test.response: the status must be in 100..599";
  { status; headers = []; body }

type error =
  | Dns of string
  | Connect of string
  | Tls of string
  | Timeout of int
  | Too_large of int
  | Malformed of string
  | Closed of string
  | Quota_exhausted

exception Fail of error

let fail e = raise (Fail e)
let is_digit c = c >= '0' && c <= '9'

(* [HTTP/1.x SSS] then end or [SP reason] *)
let status_line l =
  let n = String.length l in
  let v = if n >= 9 then String.sub l 0 9 else "" in
  if (v <> "HTTP/1.1 " && v <> "HTTP/1.0 ") || n < 12 || not (is_digit l.[9] && is_digit l.[10] && is_digit l.[11])
     || (n > 12 && l.[12] <> ' ')
  then fail (Malformed "status");
  let s = int_of_string (String.sub l 9 3) in
  if s < 100 || s > 599 then fail (Malformed "status");
  s

let max_interim = 8
let max_fields = 100

(* the content-length fields: one value (repeats must be the same digits) *)
let content_length ~max_body = function
  | [] -> None
  | c :: rest ->
      if c = "" || not (String.for_all is_digit c) then fail (Malformed "content-length");
      if List.exists (fun x -> x <> c) rest then fail (Malformed "content-length");
      let digits = String.length c in
      let n = if digits > 18 then max_int else int_of_string c in
      if n > max_body then fail (Too_large max_body);
      Some n

let read_to_eof ~max_body ic b =
  let rec go total =
    match Eio.Buf_read.ensure ic 1 with
    | exception End_of_file -> ()
    | () ->
        let k = Eio.Buf_read.buffered_bytes ic in
        if total + k > max_body then fail (Too_large max_body);
        Buffer.add_string b (Eio.Buf_read.take k ic);
        go (total + k)
  in
  go 0

(* the response on [ic] (a Buf_read bounded at Wire.header_bound: the bound is on what is buffered, and every body
   read takes at most 32 KiB at a time, so a body may be longer) *)
let read_response ~clean ~meth ~max_body ic =
  let used = ref 0 in
  let rec final skipped =
    let st = status_line (Wire.head_line ~used ic) in
    (* the field-count cap raises 431 only after head_line accepted the line, so [used] is still within the head
       bound; the byte cap raises 431 with [used] past it *)
    let fields =
      try Wire.head_fields ~max_fields ~used ic with Wire.Refuse 431 when !used <= Wire.header_bound -> fail (Too_large max_fields)
    in
    if st >= 200 then (st, fields)
    else if st = 101 || skipped >= max_interim then fail (Malformed "1xx")
    else final (skipped + 1)
  in
  let status, fields = final 0 in
  let headers = List.map (fun (k, v) -> (String.lowercase_ascii k, v)) fields in
  let all n = List.filter_map (fun (k, v) -> if k = n then Some v else None) headers in
  let read_into size f = let b = Buffer.create size in f b; Buffer.contents b in
  let body =
    if meth = Head || status = 204 || status = 304 then ""
    else
      match (all "transfer-encoding", all "content-length") with
      | _ :: _, _ :: _ -> fail (Malformed "framing")
      | [ te ], [] ->
          if String.lowercase_ascii te = "chunked" then read_into 1024 (Wire.read_chunked ~max_body ic)
          else fail (Malformed "transfer-encoding")
      | _ :: _ :: _, [] -> fail (Malformed "transfer-encoding")
      | [], cl -> (
          (* to EOF, complete only when [clean ()] holds once EOF is reached: under TLS the peer's
             close_notify, not a bare FIN (RFC 9112 9.8); a cut stream is the truncation error, Closed "eof" *)
          match content_length ~max_body cl with
          (* a known length (at most max_body, checked above) sizes the buffer once, so a large body
             peaks near its own size rather than near three times it *)
          | Some n -> read_into n (Wire.take_exact ic n)
          | None ->
              let b = read_into 1024 (read_to_eof ~max_body ic) in
              if clean () then b else raise Wire.Truncated)
  in
  { status; headers; body }

(* ---------- clients ---------- *)

type conn = [ Eio.Flow.two_way_ty | Eio.Resource.close_ty ] Eio.Resource.t

type client = {
  deadline : 'a. float -> (unit -> 'a) -> 'a;  (** raises [Eio.Time.Timeout] when the time runs out *)
  dial : sw:Eio.Switch.t -> origin -> conn;  (** raises [Fail (Dns _ | Connect _)] *)
  tls : Tls.Config.client option;  (** [None]: plain text (the test client only) *)
}

let where o = o.host ^ ":" ^ string_of_int o.port

let net_dial (net : _ Eio.Net.t) ~sw o =
  let addrs =
    match Eio.Net.getaddrinfo_stream ~service:(string_of_int o.port) net o.host with
    | l -> l
    | exception (Eio.Cancel.Cancelled _ as e) -> raise e
    | exception (Eio.Io _ as e) -> fail (Dns (o.host ^ ": " ^ Printexc.to_string e))
  in
  if addrs = [] then fail (Dns (o.host ^ ": no address"));
  let rec go last = function
    | [] -> fail (Connect (where o ^ ": " ^ last))
    | a :: rest -> (
        match Eio.Net.connect ~sw net a with
        | s -> (s :> conn)
        | exception (Eio.Cancel.Cancelled _ as e) -> raise e
        | exception (Eio.Io _ as e) -> go (Printexc.to_string e) rest)
  in
  go "no address" addrs

let custom_dial dial ~sw o =
  match dial ~sw o.host o.port with
  | c -> c
  | exception (Eio.Cancel.Cancelled _ as e) -> raise e
  | exception (Eio.Io _ as e) -> fail (Connect (where o ^ ": " ^ Printexc.to_string e))

let config_of certs = Tls.Config.client ~authenticator:(X509.Authenticator.chain_of_trust ~time:(fun () -> Some (Ptime_clock.now ())) certs) ()

(* the decoded anchors, non-empty and immutable; the authenticator is built inside [client] *)
type trust = X509.Certificate.t list

let make_client clock dial cfg = { deadline = (fun s f -> Eio.Time.with_timeout_exn clock s f); dial; tls = Some cfg }

let client_with ~what clock dial (trust : trust) =
  Nl_rt_tls.ensure_rng ();
  match config_of trust with
  | Error (`Msg _) -> Nl_rt.abort ("nl: " ^ what ^ ": the TLS configuration was refused")
  | Ok cfg -> make_client clock dial cfg

let client (net : _ Eio.Net.t) clock trust = client_with ~what:"Https.client" clock (net_dial net) trust

let client_of_anchors ?dial (env : Eio_unix.Stdenv.base) certs =
  let dial = match dial with Some d -> custom_dial d | None -> net_dial env#net in
  client_with ~what:"Https.client_of_anchors" env#clock dial certs

let trust_paths =
  [ "/etc/ssl/certs/ca-certificates.crt"; "/etc/pki/ca-trust/extracted/pem/tls-ca-bundle.pem"; "/etc/ssl/ca-bundle.pem" ]

let trust_cap = 16 * 1024 * 1024

(* the file when it exists: [Ok None] absent, [Error] unreadable or over the cap *)
let load_trust p =
  try
    Eio.Path.with_open_in p (fun f ->
        let r = Eio.Buf_read.of_flow ~max_size:(trust_cap + 1) f in
        let s = Eio.Buf_read.take_all r in
        if String.length s > trust_cap then Error "trust store: larger than 16 MiB" else Ok (Some s))
  with
  | Eio.Cancel.Cancelled _ as e -> raise e
  | Eio.Buf_read.Buffer_limit_exceeded -> Error "trust store: larger than 16 MiB"
  | Eio.Io (Eio.Fs.E (Eio.Fs.Not_found _), _) -> Ok None
  | Eio.Io _ as e -> Error ("trust store: " ^ Printexc.to_string e)

let trust_env_at (dir : Eio.Fs.dir_ty Eio.Path.t) paths =
  let rec first = function
    | [] -> Error "trust store: none of the known bundle files exists"
    | p :: rest -> ( match load_trust Eio.Path.(dir / p) with Ok None -> first rest | Ok (Some s) -> Ok s | Error e -> Error e)
  in
  Result.bind (first paths) Nl_rt_tls.certs_of_pem

let trust_env (env : Eio_unix.Stdenv.base) = trust_env_at env#fs trust_paths

(* trust_env then client, except that a configuration refusal stays an [Error] with its "trust store: " text *)
let client_env (env : Eio_unix.Stdenv.base) =
  Nl_rt_tls.ensure_rng ();
  match trust_env env with
  | Error e -> Error e
  | Ok trust -> (
      match config_of trust with
      | Error (`Msg m) -> Error ("trust store: " ^ m)
      | Ok cfg -> Ok (make_client env#clock (net_dial env#net) cfg))

let test_mark () = Nl_rt.Deploy.marked ~getenv:Sys.getenv_opt ~in_process:(Nl_rt.under_test ())

let pair_client ?(marked = false) handler =
  let dial ~sw _o =
    let a, b = Unix.socketpair Unix.PF_UNIX Unix.SOCK_STREAM 0 in
    let srv = Eio_unix.Net.import_socket_stream ~sw ~close_unix:true a in
    let cli = Eio_unix.Net.import_socket_stream ~sw ~close_unix:true b in
    Eio.Fiber.fork_daemon ~sw (fun () ->
        Nl_rt_web.serve_flow ~test_mark:(fun () -> marked)
          (srv :> Eio.Flow.source_ty Eio.Resource.t) (srv :> Eio.Flow.sink_ty Eio.Resource.t) handler;
        (try Eio.Flow.shutdown srv `All with Eio.Io _ -> ());
        `Stop_daemon);
    (cli :> conn)
  in
  { deadline = (fun s f -> Eio.Fiber.first f (fun () -> Eio_unix.sleep s; raise Eio.Time.Timeout)); dial; tls = None }

let test_client handler =
  if not (test_mark ()) then Nl_rt.abort "nl: Https.Test.client: only under nl test";
  pair_client ~marked:true handler

(* ---------- the installed trust ---------- *)

(* the trust is set once (first Ok wins); the clock is REPLACED by a later install, since a clock from a finished
   Eio_main.run is unsound. Under the test mark only [test_slot] is read *)
let installed : (trust * float Eio.Time.clock_ty Eio.Resource.t) option Atomic.t = Atomic.make None
let test_slot : client option Atomic.t = Atomic.make None

let install_with (env : Eio_unix.Stdenv.base) read =
  match Atomic.get installed with
  | Some (t, _) ->
      Atomic.set installed (Some (t, env#clock));
      Ok ()
  | None -> (
      match read () with
      | Error e -> Error e
      | Ok t ->
          (* a concurrent first install may have won: its trust is kept *)
          ignore (Atomic.compare_and_set installed None (Some (t, env#clock)));
          Ok ())

let install_env env = install_with env (fun () -> trust_env env)

let install_anchors env certs =
  if certs = [] then Nl_rt.abort "nl: Https.install_anchors: no certificate";
  ignore (install_with env (fun () -> Ok certs))

let client_of_net net =
  if test_mark () then
    match Atomic.get test_slot with
    | Some c -> Ok c
    | None -> Error "trust store: not installed (under test: call Https.Test.install)"
  else
    match Atomic.get installed with
    | Some (t, clock) -> Ok (client net clock t)
    | None -> Error "trust store: not installed (call Https.install at startup)"

let installed_clock_for_test () = Option.map snd (Atomic.get installed)

let test_install handler = Atomic.set test_slot (Some (test_client handler))

let test_uninstall () =
  Atomic.set installed None;
  Atomic.set test_slot None

(* ---------- sending ---------- *)

(* the raw flow under TLS, recording whether ITS read reached End_of_file. tls-eio ends with
   End_of_file both after the peer's close_notify and after a bare FIN; only the second reaches the raw read *)
module Watch = struct
  type t = { raw : conn; eof : bool ref }

  let read_methods = []

  let single_read t buf =
    match Eio.Flow.single_read t.raw buf with
    | n -> n
    | exception End_of_file ->
        t.eof := true;
        raise End_of_file

  let single_write t bufs = Eio.Flow.single_write t.raw bufs
  let copy t ~src = Eio.Flow.copy src t.raw
  let shutdown t cmd = Eio.Flow.shutdown t.raw cmd
  let close t = Eio.Resource.close t.raw
end

let watch_handler =
  Eio.Resource.handler
    [ H (Eio.Flow.Pi.Source, (module Watch)); H (Eio.Flow.Pi.Sink, (module Watch));
      H (Eio.Flow.Pi.Shutdown, (module Watch)); H (Eio.Resource.Close, Watch.close) ]

(* the TLS flow and [clean]: true unless the raw stream ended (read it once EOF is reached) *)
let wrap_tls cfg o raw =
  let t o m = fail (Tls (o.host ^ ": " ^ m)) in
  let eof = ref false in
  let watched : [ Eio.Flow.two_way_ty | Eio.Resource.close_ty ] Eio.Resource.t = Eio.Resource.T ({ Watch.raw; eof }, watch_handler) in
  match Tls_eio.client_of_flow cfg ~host:o.dn watched with
  | f -> ((f :> Eio.Flow.two_way_ty Eio.Resource.t), fun () -> not !eof)
  | exception (Eio.Cancel.Cancelled _ as e) -> raise e
  | exception Tls_eio.Tls_failure f -> t o (Tls.Engine.string_of_failure f)
  | exception Tls_eio.Tls_alert a -> t o ("alert " ^ Tls.Packet.alert_type_to_string a)
  | exception End_of_file -> t o "closed during the handshake"
  | exception (Eio.Io _ as e) -> t o (Printexc.to_string e)

let timeout_ms us = if us >= max_int - 999 then max_int / 1000 else (us + 999) / 1000

let exchange c r (connect : sw:Eio.Switch.t -> Eio.Flow.two_way_ty Eio.Resource.t * (unit -> bool)) =
  match request_refusal r with
  | Some w -> Nl_rt.Outcome.Refused (Malformed w)
  | None -> (
      if r.timeout_us <= 0 then Nl_rt.Outcome.Refused (Timeout 0)
      else
        (* in order, stopping at the first that cannot pay; the earlier spends are not refunded (charge before) *)
        let paid = List.for_all (fun (q, n) -> Nl_rt.Quota.spend q n = Nl_rt.Quota.Spent) r.origin.quotas in
        if not paid then Nl_rt.Outcome.Refused Quota_exhausted
        else
          let written = ref false in
          let classify e = if (not !written) || r.meth <> Post then Nl_rt.Outcome.Refused e else Nl_rt.Outcome.Unknown e in
          let at = r.origin.host ^ r.path in
          let bytes = request_bytes r in
          match
            Eio.Switch.run (fun sw ->
                c.deadline (float_of_int r.timeout_us /. 1e6) (fun () ->
                    let flow, clean = connect ~sw in
                    written := true;
                    Eio.Flow.copy_string bytes flow;
                    let ic = Eio.Buf_read.of_flow ~max_size:Wire.header_bound flow in
                    read_response ~clean ~meth:r.meth ~max_body:r.max_body ic))
          with
          | resp -> Nl_rt.Outcome.Done resp
          | exception
              ((Eio.Cancel.Cancelled _ | Nl_rt.Aborted _ | Stack_overflow | Out_of_memory | Sys.Break | Assert_failure _
               | Match_failure _) as e) ->
              raise e
          | exception Eio.Time.Timeout -> classify (Timeout (timeout_ms r.timeout_us))
          | exception Fail e -> classify e
          | exception Wire.Refuse 413 -> classify (Too_large r.max_body)
          | exception Wire.Refuse 431 -> classify (Too_large Wire.header_bound)
          | exception Wire.Refuse _ -> classify (Malformed "frame")
          | exception Eio.Buf_read.Buffer_limit_exceeded -> classify (Too_large Wire.header_bound)
          | exception (Wire.Truncated | End_of_file) -> classify (Closed "eof")
          | exception Tls_eio.Tls_failure f -> classify (Tls (r.origin.host ^ ": " ^ Tls.Engine.string_of_failure f))
          | exception Tls_eio.Tls_alert a -> classify (Tls (r.origin.host ^ ": alert " ^ Tls.Packet.alert_type_to_string a))
          | exception (Eio.Io _ as e) -> classify (Closed (at ^ ": " ^ Printexc.to_string e))
          | exception e -> classify (Closed (at ^ ": " ^ Printexc.exn_slot_name e)))

let plain_clean () = true

let send c r =
  exchange c r (fun ~sw ->
      let raw = c.dial ~sw r.origin in
      match c.tls with None -> ((raw :> Eio.Flow.two_way_ty Eio.Resource.t), plain_clean) | Some cfg -> wrap_tls cfg r.origin raw)

let send_flow c r ~flow = exchange c r (fun ~sw:_ -> ((flow :> Eio.Flow.two_way_ty Eio.Resource.t), plain_clean))
