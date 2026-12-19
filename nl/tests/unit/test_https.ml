(* the outbound HTTPS runtime nl_rt.https. Nothing here resolves a name, opens a
   TCP connection, handshakes with a real host or reads the trust store: responses come from Eio.Flow.string_source
   behind a recording two-way flow, exchanges run over Unix.socketpair imported into Eio, TLS runs in process with
   certificates generated in memory, and every origin host is a name nobody resolves. *)

module H = Nl_rt_https
module W = Nl_rt_web
module O = Nl_rt.Outcome
module C = Cohttp.Response.Private.Make (Cohttp_eio.Private.IO)

let str = Fun.id
let showl l = "[" ^ String.concat "; " l ^ "]"
let has hay needle = try ignore (Str.search_forward (Str.regexp_string needle) hay 0); true with Not_found -> false

let show_error = function
  | H.Dns s -> "Dns " ^ s
  | H.Connect s -> "Connect " ^ s
  | H.Tls s -> "Tls " ^ s
  | H.Timeout n -> Printf.sprintf "Timeout %d" n
  | H.Too_large n -> Printf.sprintf "Too_large %d" n
  | H.Malformed s -> "Malformed " ^ s
  | H.Closed s -> "Closed " ^ s
  | H.Quota_exhausted -> "Quota_exhausted"

let show_outcome = function
  | O.Done r -> Printf.sprintf "Done %d %S" (H.status_of r) (H.body_of r)
  | O.Refused e -> "Refused " ^ show_error e
  | O.Unknown e -> "Unknown " ^ show_error e

let error_text = function O.Done _ -> "" | O.Refused e | O.Unknown e -> show_error e

(* a two-way flow reading a fixed string and recording every byte written to it *)
module Fake = struct
  type t = { src : Eio.Flow.source_ty Eio.Resource.t; out : Buffer.t }

  let read_methods = []
  let single_read t buf = Eio.Flow.single_read t.src buf

  let single_write t bufs =
    List.fold_left (fun n c -> Buffer.add_string t.out (Cstruct.to_string c); n + Cstruct.length c) 0 bufs

  let copy t ~src = Eio.Flow.Pi.simple_copy ~single_write t ~src
  let shutdown _ _ = ()
end

let fake_handler = Eio.Flow.Pi.two_way (module Fake)

let fake input =
  let out = Buffer.create 256 in
  let src = (Eio.Flow.string_source input :> Eio.Flow.source_ty Eio.Resource.t) in
  (Eio.Resource.T ({ Fake.src; out }, fake_handler), out)

(* a two-way flow that swallows every write and raises [e] on the first read *)
module Boom = struct
  type t = exn

  let read_methods = []
  let single_read e _ = raise e
  let single_write _ bufs = List.fold_left (fun n c -> n + Cstruct.length c) 0 bufs
  let copy t ~src = Eio.Flow.Pi.simple_copy ~single_write t ~src
  let shutdown _ _ = ()
end

let boom_handler = Eio.Flow.Pi.two_way (module Boom)

let boom req e =
  Eio_main.run @@ fun env ->
  let c = H.client_of_anchors env [] in
  H.send_flow c req ~flow:(Eio.Resource.T (e, boom_handler))

let origin = H.origin_lit "https://api.example.test"

(* [send_flow] of [req] over a fake flow answering [input]: the outcome and the bytes written *)
let over ?(req = H.get origin [ "v1"; "x" ]) input =
  Eio_main.run @@ fun env ->
  let c = H.client_of_anchors env [] in
  let flow, out = fake input in
  let o = H.send_flow c req ~flow in
  (o, Buffer.contents out)

let outcome ?req input = show_outcome (fst (over ?req input))

(* one exchange over a socketpair: [server] runs on one end (cancelled once the send returns), the send on the other *)
let pair ?client (server : Eio.Flow.two_way_ty Eio.Resource.t -> unit) req =
  let a, b = Unix.socketpair Unix.PF_UNIX Unix.SOCK_STREAM 0 in
  Eio_main.run @@ fun env ->
  let c = match client with Some f -> f env | None -> H.client_of_anchors env [] in
  Eio.Switch.run @@ fun sw ->
  let srv = Eio_unix.Net.import_socket_stream ~sw ~close_unix:true a in
  let cli = Eio_unix.Net.import_socket_stream ~sw ~close_unix:true b in
  Eio.Fiber.fork_daemon ~sw (fun () ->
      (try server (srv :> Eio.Flow.two_way_ty Eio.Resource.t) with Eio.Cancel.Cancelled _ as e -> raise e | _ -> ());
      (try Eio.Flow.shutdown srv `All with Eio.Io _ -> ());
      `Stop_daemon);
  H.send_flow c req ~flow:cli

let web handler (f : Eio.Flow.two_way_ty Eio.Resource.t) =
  W.serve_flow (f :> Eio.Flow.source_ty Eio.Resource.t) (f :> Eio.Flow.sink_ty Eio.Resource.t) handler

let ok_head = "HTTP/1.1 200 OK\r\n"
let cl n = Printf.sprintf "content-length: %d\r\n" n

(* ---------- in-process TLS ---------- *)

let tm y = Option.get (Ptime.of_date (y, 1, 1))

(* a self-signed P-256 certificate usable as its own anchor: CA true and a DNS SAN *)
let self_signed ?(host = "https-test") ?(from = 2020) ?(until = 2100) () =
  Nl_rt_tls.ensure_rng ();
  let key = X509.Private_key.generate `P256 in
  let dn = [ X509.Distinguished_name.(Relative_distinguished_name.singleton (CN host)) ] in
  let csr = Result.get_ok (X509.Signing_request.create dn key) in
  let extensions =
    X509.Extension.(
      add Subject_alt_name (false, X509.General_name.(singleton DNS [ host ])) (singleton Basic_constraints (true, (true, None))))
  in
  let cert = Result.get_ok (X509.Signing_request.sign csr ~valid_from:(tm from) ~valid_until:(tm until) ~extensions key dn) in
  (cert, key)

let good = lazy (self_signed ())
let other = lazy (self_signed ())
let expired = lazy (self_signed ~from:2001 ~until:2002 ())

(* a TLS client whose dialler is a socketpair with [server] on the far end *)
let tls_send ?(anchors = fun () -> [ fst (Lazy.force good) ]) ~server req =
  Eio_main.run @@ fun env ->
  let dial ~sw _host _port =
    let a, b = Unix.socketpair Unix.PF_UNIX Unix.SOCK_STREAM 0 in
    let srv = Eio_unix.Net.import_socket_stream ~sw ~close_unix:true a in
    let cli = Eio_unix.Net.import_socket_stream ~sw ~close_unix:true b in
    Eio.Fiber.fork_daemon ~sw (fun () ->
        (try server srv with Eio.Cancel.Cancelled _ as e -> raise e | _ -> ());
        (try Eio.Flow.shutdown srv `All with Eio.Io _ -> ());
        `Stop_daemon);
    (cli :> H.conn)
  in
  let c = H.client_of_anchors ~dial env (anchors ()) in
  H.send c req

let tls_server ?version (cert, key) handler srv =
  let cfg = Result.get_ok (Tls.Config.server ?version ~certificates:(`Single ([ cert ], key)) ()) in
  let t = Tls_eio.server_of_flow cfg srv in
  W.serve_flow (t :> Eio.Flow.source_ty Eio.Resource.t) (t :> Eio.Flow.sink_ty Eio.Resource.t) handler

let hello _ = W.text 200 "hello"

(* ---------- a fake Eio net (no DNS, no TCP) ---------- *)

(* getaddrinfo answers loopback for every name WITHOUT resolving; connect opens a Unix.socketpair with [server] on
   the far end. Nothing else is implemented *)
module Fake_net = struct
  type t = { server : H.conn -> unit; lookups : string list ref }
  type tag = [ `Generic | `Unix ]

  let listen _ ~reuse_addr:_ ~reuse_port:_ ~backlog:_ ~sw:_ _ = failwith "fake net: listen"

  let connect t ~sw _addr =
    let a, b = Unix.socketpair Unix.PF_UNIX Unix.SOCK_STREAM 0 in
    let srv = Eio_unix.Net.import_socket_stream ~sw ~close_unix:true a in
    let cli = Eio_unix.Net.import_socket_stream ~sw ~close_unix:true b in
    Eio.Fiber.fork_daemon ~sw (fun () ->
        (try t.server (srv :> H.conn) with Eio.Cancel.Cancelled _ as e -> raise e | _ -> ());
        (try Eio.Flow.shutdown srv `All with Eio.Io _ -> ());
        `Stop_daemon);
    (cli :> tag Eio.Net.stream_socket_ty Eio.Resource.t)

  let datagram_socket _ ~reuse_addr:_ ~reuse_port:_ ~sw:_ _ = failwith "fake net: datagram"

  let getaddrinfo t ~service host =
    t.lookups := host :: !(t.lookups);
    [ `Tcp ((Eio.Net.Ipaddr.V4.loopback :> Eio.Net.Ipaddr.v4v6), int_of_string service) ]

  let getnameinfo _ _ = failwith "fake net: getnameinfo"
end

let fake_net_handler = Eio.Net.Pi.network (module Fake_net)

let fake_net server : [ `Generic | `Unix ] Eio.Net.ty Eio.Resource.t =
  Eio.Resource.T ({ Fake_net.server; lookups = ref [] }, fake_net_handler)

(* a server-side raw flow whose writes are buffered while [hold] is set (to send several TLS records in one write) *)
module Hold = struct
  type t = { raw : H.conn; hold : bool ref; buf : Buffer.t }

  let read_methods = []
  let single_read t b = Eio.Flow.single_read t.raw b

  let single_write t bufs =
    if !(t.hold) then (
      List.iter (fun c -> Buffer.add_string t.buf (Cstruct.to_string c)) bufs;
      Cstruct.lenv bufs)
    else Eio.Flow.single_write t.raw bufs

  let copy t ~src = Eio.Flow.Pi.simple_copy ~single_write t ~src
  let shutdown t c = Eio.Flow.shutdown t.raw c
  let close t = Eio.Resource.close t.raw
end

let hold_handler =
  Eio.Resource.handler
    [ H (Eio.Flow.Pi.Source, (module Hold)); H (Eio.Flow.Pi.Sink, (module Hold)); H (Eio.Flow.Pi.Shutdown, (module Hold));
      H (Eio.Resource.Close, Hold.close) ]

(* a temp directory as an Eio path, with [files] (name, bytes) written by the stdlib *)
let trust_dir files =
  let d = Testlib.temp_dir "nl-https-trust" "" in
  List.iter (fun (n, b) -> Out_channel.with_open_bin (Filename.concat d n) (fun oc -> output_string oc b)) files;
  d

let show_trust = function Ok _ -> "ok" | Error e -> "error " ^ e
let pem_of (cert, _) = X509.Certificate.encode_pem cert

(* the TLS server answering [answer] after the request head; [notify] then sends close_notify before returning *)
let tls_answer ~notify answer srv =
  let cert, key = Lazy.force good in
  let cfg = Result.get_ok (Tls.Config.server ~certificates:(`Single ([ cert ], key)) ()) in
  let t = Tls_eio.server_of_flow cfg srv in
  let ic = Eio.Buf_read.of_flow ~max_size:65536 t in
  let rec head () = match W.Wire.crlf_line ic with "" -> () | _ -> head () in
  head ();
  Eio.Flow.copy_string answer t;
  if notify then Eio.Flow.shutdown t `Send;
  (* then the raw socket's own FIN (the dialler shuts it): after close_notify, a clean end *)
  Eio.Flow.shutdown srv `Send


(* ---------- the cohttp oracle ---------- *)

type relation = Equal | Nl_refuses | Cohttp_refuses | Differs

let show_relation = function Equal -> "Equal" | Nl_refuses -> "Nl_refuses" | Cohttp_refuses -> "Cohttp_refuses" | Differs -> "Differs"

let cohttp_view raw =
  let ic = Eio.Buf_read.of_string raw in
  match C.read ic with
  | exception e -> Error ("raises " ^ Printexc.exn_slot_name e)
  | `Eof -> Error "eof"
  | `Invalid m -> Error ("invalid " ^ m)
  | `Ok r -> (
      let body () =
        match Cohttp.Response.has_body r with
        | `No -> ""
        | `Yes | `Unknown ->
            let rd = C.make_body_reader r ic in
            let b = Buffer.create 64 in
            let rec go () =
              match C.read_body_chunk rd with
              | Cohttp.Transfer.Chunk s -> Buffer.add_string b s; go ()
              | Cohttp.Transfer.Final_chunk s -> Buffer.add_string b s
              | Cohttp.Transfer.Done -> ()
            in
            go ();
            Buffer.contents b
      in
      match body () with
      | exception e -> Error ("body raises " ^ Printexc.exn_slot_name e)
      | b -> Ok (Http.Status.to_int (Http.Response.status r), b))

let nl_view raw = match fst (over raw) with O.Done r -> Ok (H.status_of r, H.body_of r) | o -> Error (show_outcome o)

let relation raw =
  match (nl_view raw, cohttp_view raw) with
  | Ok a, Ok b -> if a = b then Equal else Differs
  | Error _, Ok _ -> Nl_refuses
  | Ok _, Error _ -> Cohttp_refuses
  | Error _, Error _ -> Equal (* both refuse *)

let l63 = String.make 63 'a'
let l64 = String.make 64 'a'
let h253 = String.concat "." [ l63; l63; l63; String.make 61 'b' ]
let h254 = String.concat "." [ l63; l63; l63; String.make 62 'b' ]
(* the origin literal table, shared with test_https_check (the check and the runtime agree) *)
let origin_rows =
  [ ("https://api.example.com", "ok api.example.com 443");
    ("HTTPS://H", "ok h 443");
    ("hTtPs://Api.Example.COM:8443", "ok api.example.com 8443");
    ("https://localhost", "ok localhost 443");
    ("https://a-b.c1", "ok a-b.c1 443");
    ("https://1.example", "ok 1.example 443");
    ("https://a.1a", "ok a.1a 443");
    ("https://a.b1-2", "ok a.b1-2 443");
    ("https://a.1e3", "ok a.1e3 443");
    ("https://h:1", "ok h 1");
    ("https://h:65535", "ok h 65535");
    ("https://" ^ l63 ^ ".x", "ok " ^ l63 ^ ".x 443");
    ("https://" ^ h253, "ok " ^ h253 ^ " 443");
    ("http://h", "error scheme must be https");
    ("ftp://h", "error scheme must be https");
    ("h", "error scheme must be https");
    ("", "error scheme must be https");
    ("https://", "error host: empty");
    ("https://u@h", "error userinfo not allowed");
    ("https://u:p@h:443", "error userinfo not allowed");
    ("https://h/", "error path not allowed");
    ("https://h/x", "error path not allowed");
    ("https://h?x", "error query not allowed");
    ("https://h#f", "error fragment not allowed");
    ("https://a.b.", "error host: trailing dot");
    ("https://a..b", "error host: empty label");
    ("https://.a", "error host: empty label");
    ("https://2130706433", "error host: IP literal not allowed");
    ("https://127.1", "error host: IP literal not allowed");
    ("https://127.0.0.1", "error host: IP literal not allowed");
    ("https://0x7f.1", "error host: IP literal not allowed");
    ("https://a.0X7F", "error host: IP literal not allowed");
    ("https://a.1-2", "error host: IP literal not allowed");
    ("https://1-2", "error host: IP literal not allowed");
    ("https://a.0x", "error host: IP literal not allowed");
    ("https://[::1]", "error host: IP literal not allowed");
    ("https://[::1]:443", "error host: IP literal not allowed");
    ("https://h:0", "error port must be 1..65535");
    ("https://h:65536", "error port must be 1..65535");
    ("https://h:", "error port must be 1..65535");
    ("https://h:44a", "error port must be 1..65535");
    ("https://h:1:2", "error port must be 1..65535");
    ("https://" ^ l64 ^ ".x", "error host: label longer than 63 bytes");
    ("https://" ^ h254, "error host: longer than 253 bytes");
    ("https://-a.b", "error host: label starts or ends with a hyphen");
    ("https://a-.b", "error host: label starts or ends with a hyphen");
    ("https://a_b.c", "error host: byte outside letters, digits and hyphen");
    ("https://a b", "error host: byte outside letters, digits and hyphen");
    ("https://h:443 ", "error port must be 1..65535") ]

let init () =
  (* ---------- the origin grammar ---------- *)
  Run.register "https-rt: Https_origin.parse: the literal table" (fun () ->
    let p s = match Https_origin.parse s with Ok (h, n) -> Printf.sprintf "ok %s %d" h n | Error e -> "error " ^ e in
    Run.eq ~show:string_of_int (String.length h253) 253;
    let rows = origin_rows in
    List.iter (fun (s, want) -> Run.eq ~show:str (p s) want) rows;
    List.iter (fun (_, w) -> if String.length w > 86 && String.starts_with ~prefix:"error" w then failwith w) rows;
    (* the drift guard: a literal the grammar admits is a Domain_name host too, so origin_opt (and
       origin_lit at module init) agrees with the check on every row *)
    List.iter
      (fun (s, want) ->
        let admitted = String.starts_with ~prefix:"ok " want in
        Run.eq ~show:(fun (s, b) -> Printf.sprintf "%S origin_opt %b" s b) (s, Option.is_some (H.origin_opt s)) (s, admitted))
      rows);
  Run.register "https-rt: origins: origin_lit, origin_opt, host_of, port_of, the abort" (fun () ->
    let o = H.origin_lit "HTTPS://Api.Example.Test:8443" in
    Run.eq ~show:str (H.host_of o) "api.example.test";
    Run.eq ~show:string_of_int (H.port_of o) 8443;
    Run.eq ~show:string_of_int (H.port_of origin) 443;
    Run.eq ~show:str (match H.origin_opt "https://127.1" with Some _ -> "some" | None -> "none") "none";
    Run.eq ~show:str (match H.origin_opt "https://cfg.example" with Some o -> H.host_of o | None -> "none") "cfg.example";
    Run.eq ~show:str (Testlib.abort_of (fun () -> H.origin_lit "http://x")) "nl: Https.origin: scheme must be https";
    Run.eq ~show:str (Testlib.abort_of (fun () -> H.with_quota origin (Nl_rt.Quota.make ~limit:1) 0))
      "nl: Https.with-quota: the cost must be positive";
    Run.eq ~show:str (Testlib.abort_of (fun () -> H.with_max_body 0 (H.get origin [])))
      "nl: Https.with-max-body: the cap must be in 1..67108864";
    (* Test.response's status range, refined in the prelude, checked again here *)
    Run.eq ~show:string_of_int (H.status_of (H.test_response 100 "")) 100;
    Run.eq ~show:string_of_int (H.status_of (H.test_response 599 "")) 599;
    Run.eq ~show:str (Testlib.abort_of (fun () -> H.test_response 99 "")) "nl: Https.Test.response: the status must be in 100..599";
    Run.eq ~show:str (Testlib.abort_of (fun () -> H.test_response 600 "")) "nl: Https.Test.response: the status must be in 100..599");
  (* ---------- the writer ---------- *)
  Run.register "https-rt: writer: golden bytes for a GET with params and a POST with a bearer" (fun () ->
    let g =
      H.get (H.origin_lit "https://API.Example.test") [ "v1"; "a b"; "é" ]
      |> H.with_param "q" "x&y=z" |> H.with_param "k" "1" |> H.with_header "X-Trace" "t1" |> H.with_header "x-trace" "t2"
    in
    Run.eq ~show:str (H.test_request_line g) "GET /v1/a%20b/%C3%A9?q=x%26y%3Dz&k=1 HTTP/1.1";
    Run.eq ~show:str (H.request_bytes g)
      "GET /v1/a%20b/%C3%A9?q=x%26y%3Dz&k=1 HTTP/1.1\r\nhost: api.example.test\r\nuser-agent: nl-http/1\r\naccept-encoding: identity\r\nconnection: close\r\nx-trace: t1\r\nx-trace: t2\r\n\r\n";
    Run.eq ~show:str (H.test_request_line (H.head origin [])) "HEAD / HTTP/1.1";
    let p =
      H.post (H.origin_lit "https://api.example.test:8443") [ "chat" ] ~content_type:"text/plain" "{}"
      |> H.with_bearer (Nl_rt.Secret.of_string "tok-old") |> H.with_bearer (Nl_rt.Secret.of_string "tok-123")
      |> H.with_header "Content-Type" "application/json" |> H.with_header "User-Agent" "nl-test"
      |> H.with_secret_header "X-Api-Key" (Nl_rt.Secret.of_string "key-9")
    in
    let bytes = H.request_bytes p in
    Run.eq ~show:str bytes
      "POST /chat HTTP/1.1\r\nhost: api.example.test:8443\r\nuser-agent: nl-test\r\naccept-encoding: identity\r\nconnection: close\r\ncontent-length: 2\r\ncontent-type: application/json\r\nauthorization: Bearer tok-123\r\nx-api-key: key-9\r\n\r\n{}";
    Run.eq ~show:showl (H.test_header_names p)
      [ "host"; "user-agent"; "accept-encoding"; "connection"; "content-length"; "content-type"; "authorization"; "x-api-key" ];
    Run.eq ~show:showl (H.test_header_names g) [ "host"; "user-agent"; "accept-encoding"; "connection"; "x-trace"; "x-trace" ];
    if List.exists (fun n -> has n "tok" || has n "key-9") (H.test_header_names p) then failwith "a value in the names";
    (* the bytes on the wire are request_bytes *)
    let _, wrote = over ~req:p (ok_head ^ cl 0 ^ "\r\n") in
    Run.eq ~show:str wrote bytes;
    (* every failure of the POST names neither a secret, the query, a header value nor the body *)
    let q = p |> H.with_param "qq" "pval" |> H.with_header "x-h" "hval" in
    List.iter
      (fun input ->
        let t = error_text (fst (over ~req:q input)) in
        if t = "" then failwith ("no failure for " ^ input);
        List.iter (fun s -> if has t s then failwith (Printf.sprintf "%S leaks %S" t s)) [ "tok-123"; "key-9"; "pval"; "hval"; "{}" ])
      [ ""; ok_head ^ cl 9 ^ "\r\nab"; "HTTP/9 x\r\n\r\n"; ok_head ^ "transfer-encoding: gzip\r\n\r\n" ];
    (* the other error texts: an Eio.Io on read, the catch-all (an exception whose own text holds the secret), a
       broken pipe while the body is written, and the TLS refusals; the body is a marker that is not elsewhere *)
    let marker = "bodymark" in
    let q_body = H.post (H.origin_lit "https://api.example.test:8443") [ "chat" ] ~content_type:"text/plain" marker
      |> H.with_bearer (Nl_rt.Secret.of_string "tok-123") |> H.with_secret_header "X-Api-Key" (Nl_rt.Secret.of_string "key-9")
      |> H.with_param "qq" "pval" |> H.with_header "x-h" "hval" in
    let big = H.post (H.origin_lit "https://api.example.test:8443") [ "chat" ] ~content_type:"text/plain"
        (String.concat "" (List.init (1 lsl 19) (fun _ -> marker)))
      |> H.with_bearer (Nl_rt.Secret.of_string "tok-123") |> H.with_secret_header "X-Api-Key" (Nl_rt.Secret.of_string "key-9")
      |> H.with_param "qq" "pval" |> H.with_header "x-h" "hval" in
    let clean what o =
      let t = error_text o in
      if t = "" then failwith ("no failure for " ^ what);
      List.iter (fun s -> if has t s then failwith (Printf.sprintf "%s: %S leaks %S" what t s)) [ "tok-123"; "key-9"; "pval"; "hval"; marker ];
      t
    in
    let reset = Eio.Net.err (Eio.Net.Connection_reset (Eio_unix.Unix_error (Unix.ECONNRESET, "read", ""))) in
    let t = clean "Eio.Io on read" (boom q_body reset) in
    if not (String.starts_with ~prefix:"Closed api.example.test/chat: Eio.Io" t) then failwith t;
    let t = clean "catch-all" (boom q_body (Failure "tok-123 key-9 pval hval bodymark")) in
    Run.eq ~show:str t "Closed api.example.test/chat: Failure";
    (match boom q (Invalid_argument "tok-123") with O.Unknown (H.Closed _) -> () | o -> failwith (show_outcome o));
    (* the server reads the head only and closes: the 4 MiB body write fails (EPIPE or a reset) *)
    let head_only srv =
      let ic = Eio.Buf_read.of_flow ~max_size:65536 srv in
      let rec head () = match W.Wire.crlf_line ic with "" -> () | _ -> head () in
      head ()
    in
    (match pair head_only big with
     | O.Unknown (H.Closed _) as o -> ignore (clean "broken pipe" o)
     | o -> failwith ("broken pipe: " ^ show_outcome o));
    ignore (clean "tls name" (tls_send ~server:(tls_server (Lazy.force good) hello) q_body));
    ignore (clean "tls anchor" (tls_send ~anchors:(fun () -> [ fst (Lazy.force other) ]) ~server:(tls_server (Lazy.force good) hello) q_body)));
  Run.register "https-rt: writer: a credential name carries one field, the last one set" (fun () ->
    let s = Nl_rt.Secret.of_string in
    let fields r = List.filter (fun l -> l <> "" && l <> "\r") (String.split_on_char '\n' (H.request_bytes r)) |> List.tl in
    let base = H.get origin [] in
    let tail r = List.filteri (fun i _ -> i >= 4) (fields r) in
    Run.eq ~show:showl (tail (base |> H.with_secret_header "authorization" (s "a1") |> H.with_secret_header "Authorization" (s "a2")))
      [ "authorization: a2\r" ];
    Run.eq ~show:showl (tail (base |> H.with_secret_header "authorization" (s "Basic b1") |> H.with_bearer (s "t1")))
      [ "authorization: Bearer t1\r" ];
    Run.eq ~show:showl (tail (base |> H.with_bearer (s "t1") |> H.with_secret_header "authorization" (s "Basic b2")))
      [ "authorization: Basic b2\r" ];
    Run.eq ~show:showl
      (tail
         (base |> H.with_secret_header "cookie" (s "c1") |> H.with_secret_header "x-api-key" (s "k1")
         |> H.with_secret_header "proxy-authorization" (s "p1") |> H.with_secret_header "Cookie" (s "c2")
         |> H.with_secret_header "proxy-authorization" (s "p2")))
      [ "x-api-key: k1\r"; "cookie: c2\r"; "proxy-authorization: p2\r" ];
    (* a name that is not a credential still appends *)
    Run.eq ~show:showl (tail (base |> H.with_secret_header "x-api-key" (s "k1") |> H.with_secret_header "x-api-key" (s "k2")))
      [ "x-api-key: k1\r"; "x-api-key: k2\r" ];
    Run.eq ~show:showl (H.test_header_names (base |> H.with_bearer (s "t1") |> H.with_bearer (s "t2") |> H.with_secret_header "cookie" (s "c")))
      [ "host"; "user-agent"; "accept-encoding"; "connection"; "authorization"; "cookie" ]);
  Run.register "https-rt: writer: path, header name and header value refusals, nothing written" (fun () ->
    let zero req want =
      let o, wrote = over ~req (ok_head ^ cl 0 ^ "\r\n") in
      Run.eq ~show:str (show_outcome o) want;
      Run.eq ~show:str wrote ""
    in
    let mp = "Refused Malformed path" and mh = "Refused Malformed header" in
    zero (H.get origin [ "a"; ".."; "admin" ]) mp;
    zero (H.get origin [ "." ]) mp;
    zero (H.get origin [ "a"; "" ]) mp;
    zero (H.post origin [ ".." ] ~content_type:"t" "b") mp;
    zero (H.get origin [ "a" ] |> H.with_header "x-a" "v\r\nevil: 1") mh;
    zero (H.get origin [ "a" ] |> H.with_header "x-a" "v\nx") mh;
    zero (H.get origin [ "a" ] |> H.with_header "x-a" "v\000x") mh;
    zero (H.get origin [] |> H.with_header "User-Agent" "a\rb") mh;
    zero (H.post origin [] ~content_type:"a\r\nb" "") mh;
    zero (H.get origin [] |> H.with_secret_header "x-k" (Nl_rt.Secret.of_string "s\r\nx: 1")) mh;
    zero (H.get origin [] |> H.with_bearer (Nl_rt.Secret.of_string "s\n")) mh;
    List.iter
      (fun n -> zero (H.get origin [] |> H.with_header n "v") mh)
      [ "Host"; "content-length"; "Transfer-Encoding"; "connection"; "accept-encoding"; "Authorization"; "proxy-authorization"; "cookie"; ""; "x y"; "a:b" ];
    List.iter (fun n -> zero (H.get origin [] |> H.with_secret_header n (Nl_rt.Secret.of_string "v")) mh)
      [ "host"; "content-length"; "transfer-encoding"; "connection"; "accept-encoding"; "x y"; "content-type"; "User-Agent" ];
    (* a segment holding / or \ (sent as %2F / %5C, which some upstreams decode before normalising) *)
    List.iter (fun segs -> zero (H.get origin segs) mp) [ [ "../admin" ]; [ "a/b" ]; [ "..\\admin" ]; [ "a"; "b\\c" ]; [ "/" ] ];
    (* header values: every control byte but tab, and DEL, plain and secret (the server's field-value rule) *)
    List.iter
      (fun v ->
        zero (H.get origin [] |> H.with_header "x-a" v) mh;
        zero (H.get origin [] |> H.with_secret_header "x-k" (Nl_rt.Secret.of_string v)) mh;
        zero (H.get origin [] |> H.with_bearer (Nl_rt.Secret.of_string v)) mh)
      [ "a\001b"; "a\031"; "\127"; "a\x7fb"; "\027[31m" ];
    zero (H.get origin [] |> H.with_header "user-agent" "ua\x01") mh;
    zero (H.post origin [] ~content_type:"text/plain\x7f" "") mh;
    Run.eq ~show:str (outcome ~req:(H.get origin [] |> H.with_header "x-a" "a\tb c~") (ok_head ^ cl 0 ^ "\r\n")) "Done 200 \"\"";
    List.iter
      (fun n -> Run.eq ~show:str (outcome ~req:(H.get origin [] |> H.with_secret_header n (Nl_rt.Secret.of_string "v")) (ok_head ^ cl 0 ^ "\r\n")) "Done 200 \"\"")
      [ "authorization"; "proxy-authorization"; "cookie" ];
    (* the first refusal wins; a later good builder does not clear it *)
    zero (H.get origin [ ".." ] |> H.with_header "host" "x" |> H.with_header "x-ok" "y") mp;
    (* a deadline <= 0: Timeout 0 before connecting *)
    zero (H.get origin [] |> H.with_timeout (Nl_rt.Time.duration_of_us 0)) "Refused Timeout 0";
    zero (H.post origin [] ~content_type:"t" "" |> H.with_timeout (Nl_rt.Time.duration_of_ms (-5))) "Refused Timeout 0");
  (* ---------- the reader ---------- *)
  Run.register "https-rt: reader: status lines, interim responses, framing" (fun () ->
    let rows =
      [ (ok_head ^ cl 2 ^ "\r\nok", "Done 200 \"ok\"");
        ("HTTP/1.0 404 Not Found\r\n" ^ cl 0 ^ "\r\n", "Done 404 \"\"");
        ("HTTP/1.1 200\r\n" ^ cl 1 ^ "\r\nx", "Done 200 \"x\"");
        ("HTTP/1.1 503 \r\n" ^ cl 1 ^ "\r\nx", "Done 503 \"x\"");
        ("HTTP/1.1 302 Found\r\nlocation: https://elsewhere.test/\r\n" ^ cl 0 ^ "\r\n", "Done 302 \"\"");
        ("HTTP/2 200 OK\r\n\r\n", "Refused Malformed status");
        ("HTTP/1.1 99 X\r\n\r\n", "Refused Malformed status");
        ("HTTP/1.1 600 X\r\n\r\n", "Refused Malformed status");
        ("HTTP/1.1 2000 X\r\n\r\n", "Refused Malformed status");
        ("HTTP/1.1 20x OK\r\n\r\n", "Refused Malformed status");
        ("http/1.1 200 OK\r\n\r\n", "Refused Malformed status");
        ("HTTP/1.1 100 Continue\r\n\r\n" ^ ok_head ^ cl 1 ^ "\r\nx", "Done 200 \"x\"");
        (String.concat "" (List.init 8 (fun _ -> "HTTP/1.1 103 Early\r\nlink: x\r\n\r\n")) ^ ok_head ^ cl 1 ^ "\r\nx", "Done 200 \"x\"");
        (String.concat "" (List.init 9 (fun _ -> "HTTP/1.1 100 Continue\r\n\r\n")) ^ ok_head ^ cl 1 ^ "\r\nx", "Refused Malformed 1xx");
        (* 101 is no interim response: the client never asks to upgrade, and what follows is not HTTP *)
        ("HTTP/1.1 101 Switching Protocols\r\nupgrade: websocket\r\nconnection: upgrade\r\n\r\n" ^ ok_head ^ cl 1 ^ "\r\nx", "Refused Malformed 1xx");
        ("HTTP/1.1 100 Continue\r\n\r\nHTTP/1.1 101 Switching Protocols\r\n\r\n", "Refused Malformed 1xx");
        (ok_head ^ "transfer-encoding: chunked\r\n\r\n5\r\nhello\r\n6;x=1\r\n world\r\n0\r\nt: 1\r\n\r\n", "Done 200 \"hello world\"");
        (ok_head ^ "Transfer-Encoding: Chunked\r\n\r\n1\r\nz\r\n0\r\n\r\n", "Done 200 \"z\"");
        (ok_head ^ "\r\nhello world", "Done 200 \"hello world\"");
        (ok_head ^ "x-a: 1\r\n\r\n", "Done 200 \"\"");
        ("HTTP/1.1 204 No Content\r\n" ^ cl 5 ^ "\r\n", "Done 204 \"\"");
        ("HTTP/1.1 304 Not Modified\r\n" ^ cl 10 ^ "\r\n", "Done 304 \"\"");
        (ok_head ^ cl 2 ^ cl 2 ^ "\r\nok", "Done 200 \"ok\"");
        (ok_head ^ cl 2 ^ cl 3 ^ "\r\nok", "Refused Malformed content-length");
        (ok_head ^ "content-length: 1x\r\n\r\nok", "Refused Malformed content-length");
        (ok_head ^ "content-length: \r\n\r\nok", "Refused Malformed content-length");
        (ok_head ^ "content-length: 2, 2\r\n\r\nok", "Refused Malformed content-length");
        (ok_head ^ cl 2 ^ "transfer-encoding: chunked\r\n\r\n0\r\n\r\n", "Refused Malformed framing");
        (ok_head ^ "transfer-encoding: gzip\r\n\r\nxx", "Refused Malformed transfer-encoding");
        (ok_head ^ "transfer-encoding: gzip, chunked\r\n\r\n0\r\n\r\n", "Refused Malformed transfer-encoding");
        (ok_head ^ "transfer-encoding: chunked\r\ntransfer-encoding: chunked\r\n\r\n0\r\n\r\n", "Refused Malformed transfer-encoding");
        (ok_head ^ "transfer-encoding: chunked\r\n\r\nzz\r\n", "Refused Malformed frame");
        ("HTTP/1.1 200 OK\ncontent-length: 0\n\n", "Refused Malformed frame");
        (ok_head ^ "content-length: 0\n\r\n", "Refused Malformed frame");
        (ok_head ^ "x: a\000b\r\n" ^ cl 0 ^ "\r\n", "Refused Malformed frame");
        (ok_head ^ "x: a\rb\r\n" ^ cl 0 ^ "\r\n", "Refused Malformed frame");
        (ok_head ^ "no colon\r\n\r\n", "Refused Malformed frame");
        (ok_head ^ " folded: x\r\n\r\n", "Refused Malformed frame");
        ("", "Refused Closed eof");
        ("HTTP/1.1 200", "Refused Closed eof");
        (ok_head ^ "x-a: 1\r\n", "Refused Closed eof");
        (ok_head ^ cl 10 ^ "\r\nabc", "Refused Closed eof");
        (ok_head ^ "transfer-encoding: chunked\r\n\r\n5\r\nhel", "Refused Closed eof");
        (ok_head ^ "transfer-encoding: chunked\r\n\r\n5\r\nhello\r\n", "Refused Closed eof") ]
    in
    List.iter (fun (input, want) -> Run.eq ~show:(fun s -> Printf.sprintf "%S for %S" s input) (outcome input) want) rows;
    (* HEAD reads no body, whatever the framing says *)
    Run.eq ~show:str (outcome ~req:(H.head origin []) (ok_head ^ cl 5 ^ "\r\n")) "Done 200 \"\"";
    Run.eq ~show:str (outcome ~req:(H.head origin []) (ok_head ^ "transfer-encoding: gzip\r\n\r\n")) "Done 200 \"\"";
    (* the headers: names lowercased, the first value, every value *)
    match fst (over (ok_head ^ "X-A: 1\r\nx-a: 2\r\nLocation: /n\r\n" ^ cl 0 ^ "\r\n")) with
    | O.Done r ->
        Run.eq ~show:(Option.value ~default:"-") (H.header_opt r "x-A") (Some "1");
        Run.eq ~show:showl (H.header_all r "X-a") [ "1"; "2" ];
        Run.eq ~show:(Option.value ~default:"-") (H.header_opt r "location") (Some "/n");
        Run.eq ~show:(Option.value ~default:"-") (H.header_opt r "absent") None;
        Run.eq ~show:showl (H.header_all r "absent") []
    | o -> failwith (show_outcome o));
  Run.register "https-rt: reader: every cap" (fun () ->
    let small = H.get origin [ "x" ] |> H.with_max_body 10 in
    let rows =
      [ (None, ok_head ^ "x-big: " ^ String.make 70000 'a' ^ "\r\n\r\n", "Refused Too_large 65536");
        (None, ok_head ^ String.concat "" (List.init 60 (fun i -> Printf.sprintf "x-%d: %s\r\n" i (String.make 1200 'v'))) ^ "\r\n", "Refused Too_large 65536");
        (None, ok_head ^ String.concat "" (List.init 101 (fun i -> Printf.sprintf "x-%d: v\r\n" i)) ^ "\r\n", "Refused Too_large 100");
        (None, ok_head ^ String.concat "" (List.init 100 (fun i -> Printf.sprintf "x-%d: v\r\n" i)) ^ "\r\n", "Done 200 \"\"");
        (* the 64 KiB covers the interim heads too *)
        (None, String.concat "" (List.init 8 (fun _ -> "HTTP/1.1 103 Early\r\nx: " ^ String.make 9000 'a' ^ "\r\n\r\n")) ^ ok_head ^ "\r\n", "Refused Too_large 65536");
        (None, ok_head ^ cl 2_000_000 ^ "\r\n", "Refused Too_large 1048576");
        (None, ok_head ^ "content-length: 1234567890123456789012\r\n\r\n", "Refused Too_large 1048576");
        (Some small, ok_head ^ cl 11 ^ "\r\n0123456789A", "Refused Too_large 10");
        (Some small, ok_head ^ cl 10 ^ "\r\n0123456789", "Done 200 \"0123456789\"");
        (Some small, ok_head ^ "\r\n0123456789A", "Refused Too_large 10");
        (Some small, ok_head ^ "\r\n0123456789", "Done 200 \"0123456789\"");
        (Some small, ok_head ^ "transfer-encoding: chunked\r\n\r\n6\r\n012345\r\n5\r\n6789A\r\n0\r\n\r\n", "Refused Too_large 10");
        (Some small, ok_head ^ "transfer-encoding: chunked\r\n\r\nb\r\n0123456789A\r\n0\r\n\r\n", "Refused Too_large 10");
        (* a chunk size line over 1 KiB *)
        (None, ok_head ^ "transfer-encoding: chunked\r\n\r\n1;" ^ String.make 1100 'e' ^ "\r\nx\r\n0\r\n\r\n", "Refused Malformed frame") ]
    in
    List.iter (fun (req, input, want) -> Run.eq ~show:(fun s -> Printf.sprintf "%S for %d bytes" s (String.length input)) (outcome ?req input) want) rows;
    (* a body longer than the 64 KiB buffer is read in pieces: 3 MiB under a 4 MiB cap, by length and to EOF *)
    let big = String.make (3 * 1024 * 1024) 'b' in
    let req = H.get origin [] |> H.with_max_body (4 * 1024 * 1024) in
    List.iter
      (fun input ->
        match fst (over ~req input) with
        | O.Done r -> Run.eq ~show:string_of_int (String.length (H.body_of r)) (String.length big)
        | o -> failwith (show_outcome o))
      [ ok_head ^ cl (String.length big) ^ "\r\n" ^ big; ok_head ^ "\r\n" ^ big ]);
  Run.register "https-rt: reader: classification by method (GET/HEAD Refused, POST Unknown once written)" (fun () ->
    let post = H.post origin [ "p" ] ~content_type:"application/json" "{}" in
    List.iter
      (fun (input, g, h, p) ->
        Run.eq ~show:str (outcome input) g;
        Run.eq ~show:str (outcome ~req:(H.head origin []) input) h;
        Run.eq ~show:str (outcome ~req:post input) p)
      [ ("", "Refused Closed eof", "Refused Closed eof", "Unknown Closed eof");
        (ok_head ^ cl 10 ^ "\r\nabc", "Refused Closed eof", "Done 200 \"\"", "Unknown Closed eof");
        (ok_head ^ "x-a: 1\r\n", "Refused Closed eof", "Refused Closed eof", "Unknown Closed eof");
        ("HTTP/1.1 999 X\r\n\r\n", "Refused Malformed status", "Refused Malformed status", "Unknown Malformed status");
        (ok_head ^ "transfer-encoding: gzip\r\n\r\n", "Refused Malformed transfer-encoding", "Done 200 \"\"", "Unknown Malformed transfer-encoding") ];
    (* a request refusal is Refused for a POST too: nothing was written *)
    Run.eq ~show:str (outcome ~req:(H.post origin [ "" ] ~content_type:"t" "") "") "Refused Malformed path";
    Run.eq ~show:str (outcome ~req:post (ok_head ^ cl 0 ^ "\r\n")) "Done 200 \"\"");
  (* ---------- quota ---------- *)
  Run.register "https-rt: quota: spent before the send, exhausted sends nothing" (fun () ->
    let q = Nl_rt.Quota.make ~limit:1 in
    let o = H.with_quota origin q 1 in
    let resp = ok_head ^ cl 0 ^ "\r\n" in
    let a, wa = over ~req:(H.get o [ "a" ]) resp in
    Run.eq ~show:str (show_outcome a) "Done 200 \"\"";
    if wa = "" then failwith "the first send wrote nothing";
    let b, wb = over ~req:(H.post o [ "a" ] ~content_type:"t" "x") resp in
    Run.eq ~show:str (show_outcome b) "Refused Quota_exhausted";
    Run.eq ~show:str wb "";
    Run.eq ~show:string_of_int (Nl_rt.Quota.remaining q) 0;
    (* a request refusal is checked before the quota: nothing is spent *)
    let q2 = Nl_rt.Quota.make ~limit:5 in
    let _ = over ~req:(H.get (H.with_quota origin q2 2) [ ".." ]) resp in
    Run.eq ~show:string_of_int (Nl_rt.Quota.remaining q2) 5;
    let _ = over ~req:(H.get (H.with_quota origin q2 2) []) resp in
    Run.eq ~show:string_of_int (Nl_rt.Quota.remaining q2) 3;
    (* a deadline <= 0 and a malformed request are refused before the quota: nothing is spent *)
    let q3 = Nl_rt.Quota.make ~limit:4 in
    let o3 = H.with_quota origin q3 1 in
    let a, wa = over ~req:(H.get o3 [] |> H.with_timeout (Nl_rt.Time.duration_of_us 0)) resp in
    Run.eq ~show:str (show_outcome a) "Refused Timeout 0";
    Run.eq ~show:str wa "";
    let b, wb = over ~req:(H.post o3 [] ~content_type:"t" "x" |> H.with_timeout (Nl_rt.Time.duration_of_ms (-1))) resp in
    Run.eq ~show:str (show_outcome b) "Refused Timeout 0";
    Run.eq ~show:str wb "";
    Run.eq ~show:string_of_int (Nl_rt.Quota.remaining q3) 4;
    let c, wc = over ~req:(H.get o3 [] |> H.with_header "x-a" "v\001") resp in
    Run.eq ~show:str (show_outcome c) "Refused Malformed header";
    Run.eq ~show:str wc "";
    let d, _ = over ~req:(H.get o3 [] |> H.with_secret_header "content-type" (Nl_rt.Secret.of_string "v")) resp in
    Run.eq ~show:str (show_outcome d) "Refused Malformed header";
    Run.eq ~show:string_of_int (Nl_rt.Quota.remaining q3) 4);
  (* with-quota on an origin that already carries one ADDS a quota; a send spends them in order, and the
     first that cannot pay refuses it (the earlier spends stay spent), so a callee cannot escape the caller's budget *)
  Run.register "https-rt: quota: a re-quota adds, the caller's quota still binds" (fun () ->
    let resp = ok_head ^ cl 0 ^ "\r\n" in
    let caller = Nl_rt.Quota.make ~limit:1 and callee = Nl_rt.Quota.make ~limit:5 in
    let o = H.with_quota (H.with_quota origin caller 1) callee 1 in
    let a, _ = over ~req:(H.get o [ "a" ]) resp in
    Run.eq ~show:str (show_outcome a) "Done 200 \"\"";
    Run.eq ~show:string_of_int (Nl_rt.Quota.remaining caller) 0;
    Run.eq ~show:string_of_int (Nl_rt.Quota.remaining callee) 4;
    let b, wb = over ~req:(H.get o [ "a" ]) resp in
    Run.eq ~show:str (show_outcome b) "Refused Quota_exhausted";
    Run.eq ~show:str wb "";
    (* refused by the caller's quota, the first in order: the callee's is not touched *)
    Run.eq ~show:string_of_int (Nl_rt.Quota.remaining callee) 4;
    (* the other order: the callee's spend happens first and is not refunded when the caller's is exhausted *)
    let first = Nl_rt.Quota.make ~limit:5 and second = Nl_rt.Quota.make ~limit:1 in
    ignore (Nl_rt.Quota.spend second 1);
    let c, wc = over ~req:(H.get (H.with_quota (H.with_quota origin first 2) second 1) [ "a" ]) resp in
    Run.eq ~show:str (show_outcome c) "Refused Quota_exhausted";
    Run.eq ~show:str wc "";
    Run.eq ~show:string_of_int (Nl_rt.Quota.remaining first) 3);
  (* ---------- socketpair exchanges with serve_flow ---------- *)
  Run.register "https-rt: socketpair: a round trip through Web.serve_flow" (fun () ->
    let echo (r : W.request) =
      let q = String.concat "," (List.map (fun (k, v) -> k ^ "=" ^ v) (W.query_of r)) in
      let h = Option.value ~default:"-" (W.header_opt r "x-trace") in
      W.text 201 (Printf.sprintf "%s|%s|%s|%s|%s" (String.concat "/" (W.path_of r)) q h (W.host_of r) (W.body_of r))
      |> W.with_header "x-reply" "yes"
    in
    let req = H.post (H.origin_lit "https://svc.example.test:9443") [ "a b"; "c" ] ~content_type:"text/plain" "payload"
      |> H.with_param "k" "v&w" |> H.with_header "x-trace" "t9" in
    (match pair (web echo) req with
     | O.Done r ->
         Run.eq ~show:string_of_int (H.status_of r) 201;
         Run.eq ~show:str (H.body_of r) "a b/c|k=v&w|t9|svc.example.test|payload";
         Run.eq ~show:(Option.value ~default:"-") (H.header_opt r "X-Reply") (Some "yes")
     | o -> failwith (show_outcome o));
    Run.eq ~show:str (show_outcome (pair (web (fun _ -> W.not_found)) (H.get origin [ "nope" ]))) "Done 404 \"not found\"";
    Run.eq ~show:str (show_outcome (pair (web hello) (H.head origin []))) "Done 200 \"\"";
    (* the in-process pair client (test_client minus the mark check): many sends, one connection each *)
    Eio_main.run (fun _ ->
        let c = H.pair_client hello in
        for _ = 1 to 3 do Run.eq ~show:str (show_outcome (H.send c (H.get origin [ "x" ]))) "Done 200 \"hello\"" done;
        let c = H.pair_client (fun _ -> Eio.Fiber.await_cancel ()) in
        Run.eq ~show:str (show_outcome (H.send c (H.get origin [] |> H.with_timeout (Nl_rt.Time.duration_of_ms 50)))) "Refused Timeout 50"));
  Run.register "https-rt: socketpair: deadlines and a server closing mid-body" (fun () ->
    let never = web (fun _ -> Eio.Fiber.await_cancel ()) in
    let t ms r = r |> H.with_timeout (Nl_rt.Time.duration_of_ms ms) in
    Run.eq ~show:str (show_outcome (pair never (t 100 (H.get origin [])))) "Refused Timeout 100";
    Run.eq ~show:str (show_outcome (pair never (t 100 (H.head origin [])))) "Refused Timeout 100";
    Run.eq ~show:str (show_outcome (pair never (t 100 (H.post origin [] ~content_type:"t" "x")))) "Unknown Timeout 100";
    (* a sub-millisecond remainder rounds up *)
    Run.eq ~show:str (show_outcome (pair never (H.get origin [] |> H.with_timeout (Nl_rt.Time.duration_of_us 1500)))) "Refused Timeout 2";
    let cut srv =
      let ic = Eio.Buf_read.of_flow ~max_size:65536 srv in
      let rec head () = match W.Wire.crlf_line ic with "" -> () | _ -> head () in
      head ();
      Eio.Flow.copy_string (ok_head ^ cl 10 ^ "\r\nhel") srv
    in
    Run.eq ~show:str (show_outcome (pair cut (H.get origin []))) "Refused Closed eof";
    Run.eq ~show:str (show_outcome (pair cut (H.post origin [] ~content_type:"t" "x"))) "Unknown Closed eof";
    (* a server that reads the request and closes without answering *)
    let mute srv =
      let ic = Eio.Buf_read.of_flow ~max_size:65536 srv in
      let rec head () = match W.Wire.crlf_line ic with "" -> () | _ -> head () in
      head ()
    in
    Run.eq ~show:str (show_outcome (pair mute (H.get origin []))) "Refused Closed eof";
    Run.eq ~show:str (show_outcome (pair mute (H.post origin [] ~content_type:"t" "x"))) "Unknown Closed eof");
  (* ---------- TLS in process ---------- *)
  Run.register "https-rt: tls: a self-signed anchor, positive and four refusals" (fun () ->
    let host = H.origin_lit "https://https-test" in
    let srv = tls_server (Lazy.force good) hello in
    Run.eq ~show:str (show_outcome (tls_send ~server:srv (H.get host [ "x" ]))) "Done 200 \"hello\"";
    Run.eq ~show:str (show_outcome (tls_send ~server:srv (H.post host [ "x" ] ~content_type:"t" "b"))) "Done 200 \"hello\"";
    let refused what want o =
      match o with
      | O.Refused (H.Tls m) -> if not (has m want) then failwith (what ^ ": " ^ m)
      | o -> failwith (what ^ ": " ^ show_outcome o)
    in
    (* wrong host: the certificate names https-test *)
    refused "wrong host" "other-host: authentication failure" (tls_send ~server:srv (H.get (H.origin_lit "https://other-host") []));
    (* untrusted root: the anchor is another certificate *)
    refused "untrusted" "https-test: authentication failure: invalid certificate chain" (tls_send ~anchors:(fun () -> [ fst (Lazy.force other) ]) ~server:srv (H.get host []));
    (* expired *)
    refused "expired" "https-test: authentication failure"
      (tls_send ~anchors:(fun () -> [ fst (Lazy.force expired) ]) ~server:(tls_server (Lazy.force expired) hello) (H.get host []));
    (* the server answers the ClientHello with a fatal handshake_failure alert record *)
    let alert s =
      ignore (Eio.Flow.single_read s (Cstruct.create 4096));
      Eio.Flow.copy_string "\x15\x03\x03\x00\x02\x02\x28" s;
      (* stay open until the client closes, so its own reply to the alert is not a broken pipe *)
      let rec drain () = ignore (Eio.Flow.single_read s (Cstruct.create 4096)); drain () in
      try drain () with End_of_file -> ()
    in
    refused "alert" "https-test: alert handshake failure" (tls_send ~server:alert (H.post host [] ~content_type:"t" "b"));
    (* the server closes during the handshake *)
    refused "closed" "https-test: closed during the handshake" (tls_send ~server:(fun s -> ignore (Eio.Flow.single_read s (Cstruct.create 16))) (H.post host [] ~content_type:"t" "b")));
  Run.register "https-rt: tls: an unframed body ended by a bare FIN (no close_notify) is Closed eof; plain text reads it to EOF" (fun () ->
    let host = H.origin_lit "https://https-test" in
    (* the TLS server answers [answer] raw after the request head, then returns: the dialler shuts the raw socket,
       so no close_notify is ever sent (a bare FIN) *)
    let raw answer srv =
      let cert, key = Lazy.force good in
      let cfg = Result.get_ok (Tls.Config.server ~certificates:(`Single ([ cert ], key)) ()) in
      let t = Tls_eio.server_of_flow cfg srv in
      let ic = Eio.Buf_read.of_flow ~max_size:65536 t in
      let rec head () = match W.Wire.crlf_line ic with "" -> () | _ -> head () in
      head ();
      Eio.Flow.copy_string answer t
    in
    let unframed = ok_head ^ "\r\nab" in
    Run.eq ~show:str (show_outcome (tls_send ~server:(raw unframed) (H.get host [ "x" ]))) "Refused Closed eof";
    Run.eq ~show:str (show_outcome (tls_send ~server:(raw unframed) (H.post host [ "x" ] ~content_type:"t" "b"))) "Unknown Closed eof";
    (* framed bodies, and the bodiless HEAD / 204 / 304, are read under TLS *)
    Run.eq ~show:str (show_outcome (tls_send ~server:(raw (ok_head ^ cl 2 ^ "\r\nab")) (H.get host []))) "Done 200 \"ab\"";
    Run.eq ~show:str (show_outcome (tls_send ~server:(raw (ok_head ^ "transfer-encoding: chunked\r\n\r\n2\r\nab\r\n0\r\n\r\n")) (H.get host []))) "Done 200 \"ab\"";
    Run.eq ~show:str (show_outcome (tls_send ~server:(raw unframed) (H.head host []))) "Done 200 \"\"";
    Run.eq ~show:str (show_outcome (tls_send ~server:(raw "HTTP/1.1 204 No Content\r\n\r\n") (H.get host []))) "Done 204 \"\"";
    Run.eq ~show:str (show_outcome (tls_send ~server:(raw "HTTP/1.1 304 Not Modified\r\n\r\n") (H.get host []))) "Done 304 \"\"";
    (* the same bytes in plain text over a socketpair: read to EOF *)
    let plain answer srv =
      let ic = Eio.Buf_read.of_flow ~max_size:65536 srv in
      let rec head () = match W.Wire.crlf_line ic with "" -> () | _ -> head () in
      head ();
      Eio.Flow.copy_string answer srv
    in
    Run.eq ~show:str (show_outcome (pair (plain unframed) (H.get origin []))) "Done 200 \"ab\"";
    (* Sys.Break is re-raised, never an outcome *)
    match boom (H.get origin []) Sys.Break with exception Sys.Break -> () | o -> failwith (show_outcome o));
  (* ---------- the cohttp oracle ---------- *)
  Run.register "https-rt: oracle: cohttp's response reader against nl's on the same bytes" (fun () ->
    let rows =
      [ (ok_head ^ cl 5 ^ "\r\nhello", Equal);
        ("HTTP/1.0 404 Not Found\r\n" ^ cl 3 ^ "\r\nnope", Equal);
        (ok_head ^ "transfer-encoding: chunked\r\n\r\n5\r\nhello\r\n0\r\n\r\n", Equal);
        (ok_head ^ "\r\nto eof", Equal);
        ("HTTP/1.1 204 No Content\r\n\r\n", Equal);
        ("HTTP/1.1 500 Oops\r\n" ^ cl 2 ^ "\r\nno", Equal);
        ("HTTP/1.1 100 Continue\r\n\r\n" ^ ok_head ^ cl 1 ^ "\r\nx", Differs);
        ("HTTP/1.1 200 OK\ncontent-length: 2\n\nok", Nl_refuses);
        (ok_head ^ cl 2 ^ "transfer-encoding: chunked\r\n\r\n2\r\nok\r\n0\r\n\r\n", Nl_refuses);
        (ok_head ^ "transfer-encoding: gzip\r\n\r\nok", Nl_refuses);
        (ok_head ^ cl 2 ^ cl 3 ^ "\r\nokk", Nl_refuses);
        (ok_head ^ "x-big: " ^ String.make 70000 'a' ^ "\r\n" ^ cl 2 ^ "\r\nok", Nl_refuses);
        (ok_head ^ String.concat "" (List.init 150 (fun i -> Printf.sprintf "x-%d: v\r\n" i)) ^ cl 2 ^ "\r\nok", Nl_refuses);
        (ok_head ^ cl 2_000_000 ^ "\r\n" ^ String.make 2_000_000 'z', Nl_refuses);
        ("HTTP/1.1 999 Odd\r\n" ^ cl 2 ^ "\r\nok", Nl_refuses);
        (ok_head ^ cl 10 ^ "\r\nshort", Nl_refuses);
        ("HTTP/2 200 OK\r\n\r\n", Equal) ]
    in
    List.iteri
      (fun i (raw, want) -> Run.eq ~show:(fun r -> Printf.sprintf "row %d: %s" i (show_relation r)) (relation raw) want)
      rows);
  (* ---------- trust, client, the installed cell ---------- *)
  Run.register "https-rt: trust_env_at: first existing file, the 16 MiB cap, no anchor, unreadable" (fun () ->
    let good_pem = pem_of (Lazy.force good) in
    let d = trust_dir [ ("a.pem", good_pem); ("junk.pem", "not a pem bundle"); ("big.pem", String.make (16 * 1024 * 1024 + 1) 'x'); ("locked.pem", good_pem) ] in
    Unix.chmod (Filename.concat d "locked.pem") 0o000;
    Eio_main.run @@ fun env ->
    let at paths = show_trust (H.trust_env_at Eio.Path.(env#fs / d) paths) in
    Run.eq ~show:str (at [ "missing.pem"; "a.pem"; "junk.pem" ]) "ok";
    Run.eq ~show:str (at [ "missing.pem"; "junk.pem"; "a.pem" ]) "error trust store: no anchors";
    Run.eq ~show:str (at [ "big.pem"; "a.pem" ]) "error trust store: larger than 16 MiB";
    Run.eq ~show:str (at [ "missing.pem"; "other.pem" ]) "error trust store: none of the known bundle files exists";
    Run.eq ~show:str (at []) "error trust store: none of the known bundle files exists";
    let locked = at [ "locked.pem"; "a.pem" ] in
    if not (String.starts_with ~prefix:"error trust store: " locked) || locked = "error trust store: no anchors" then failwith locked);
  Run.register "https-rt: client: net, clock and trust over a fake net; positive, wrong host, untrusted root" (fun () ->
    let host = H.origin_lit "https://https-test" in
    let d = trust_dir [ ("ca.pem", pem_of (Lazy.force good)); ("other.pem", pem_of (Lazy.force other)) ] in
    let send_with file req =
      Eio_main.run @@ fun env ->
      let trust = Result.get_ok (H.trust_env_at Eio.Path.(env#fs / d) [ file ]) in
      H.send (H.client (fake_net (tls_server (Lazy.force good) hello)) env#clock trust) req
    in
    Run.eq ~show:str (show_outcome (send_with "ca.pem" (H.get host [ "x" ]))) "Done 200 \"hello\"";
    Run.eq ~show:str (show_outcome (send_with "ca.pem" (H.post host [] ~content_type:"t" "b"))) "Done 200 \"hello\"";
    let refused what want o =
      match o with
      | O.Refused (H.Tls m) -> if not (has m want) then failwith (what ^ ": " ^ m)
      | o -> failwith (what ^ ": " ^ show_outcome o)
    in
    refused "wrong host" "other-host: authentication failure" (send_with "ca.pem" (H.get (H.origin_lit "https://other-host") []));
    refused "untrusted" "https-test: authentication failure: invalid certificate chain" (send_with "other.pem" (H.get host []));
    (* the fake net saw the origin's host and port, and no real resolver ran *)
    Eio_main.run (fun env ->
        let lookups = ref [] in
        let net : [ `Generic | `Unix ] Eio.Net.ty Eio.Resource.t =
          Eio.Resource.T ({ Fake_net.server = tls_server (Lazy.force good) hello; lookups }, fake_net_handler)
        in
        let trust = Result.get_ok (H.trust_env_at Eio.Path.(env#fs / d) [ "ca.pem" ]) in
        ignore (H.send (H.client net env#clock trust) (H.get (H.origin_lit "https://https-test:8443") []));
        Run.eq ~show:showl !lookups [ "https-test" ]));
  Run.register "https-rt: client_of_net: not installed, first trust wins, each install stores its loop's clock" (fun () ->
    if Nl_rt.under_test () || Sys.getenv_opt "NL_TEST_CHILD" = Some "1" then failwith "the unit runner carries the test mark";
    H.test_uninstall ();
    Fun.protect ~finally:H.test_uninstall @@ fun () ->
    let host = H.origin_lit "https://https-test" in
    let net () = fake_net (tls_server (Lazy.force good) hello) in
    let show_c = function Ok _ -> "ok" | Error e -> "error " ^ e in
    let stored () = match H.installed_clock_for_test () with Some c -> c | None -> failwith "no clock installed" in
    Run.eq ~show:str (match H.installed_clock_for_test () with None -> "none" | Some _ -> "some") "none";
    let first_clock =
    Eio_main.run (fun env ->
        Run.eq ~show:str (show_c (H.client_of_net (net ()))) "error trust store: not installed (call Https.install at startup)";
        H.install_anchors env [ fst (Lazy.force good) ];
        let c = Result.get_ok (H.client_of_net (net ())) in
        Run.eq ~show:str (show_outcome (H.send c (H.get host []))) "Done 200 \"hello\"";
        (* a second install with other certificates keeps the first trust *)
        H.install_anchors env [ fst (Lazy.force other) ];
        let c = Result.get_ok (H.client_of_net (net ())) in
        Run.eq ~show:str (show_outcome (H.send c (H.get host []))) "Done 200 \"hello\"";
        if not (stored () == env#clock) then failwith "the first install did not store this loop's clock";
        env#clock)
    in
    (* a second loop: its install sets the cell's clock to this loop's env#clock (Atomic.set; physical equality), and a
       deadline then runs. Eio_main gives every loop the SAME clock object here, so the replacement itself is not
       observable in this process: the row pins the store, not a change *)
    Eio_main.run (fun env ->
        if not (stored () == first_clock) then failwith "the stored clock changed before the second install";
        H.install_anchors env [ fst (Lazy.force other) ];
        if not (stored () == env#clock) then failwith "the second install did not store this loop's clock";
        let never srv = ignore (Eio.Flow.single_read srv (Cstruct.create 4096)); Eio.Fiber.await_cancel () in
        let c = Result.get_ok (H.client_of_net (fake_net never)) in
        Run.eq ~show:str (show_outcome (H.send c (H.get host [] |> H.with_timeout (Nl_rt.Time.duration_of_ms 50)))) "Refused Timeout 50";
        let c = Result.get_ok (H.client_of_net (net ())) in
        Run.eq ~show:str (show_outcome (H.send c (H.get host []))) "Done 200 \"hello\"");
    (* unmarked, Test.install aborts (Test.client's mark check) and the slot stays empty *)
    let m = Testlib.abort_of (fun () -> H.test_install hello) in
    Run.eq ~show:str m "nl: Https.Test.client: only under nl test";
    H.test_uninstall ();
    Eio_main.run (fun _ ->
        Run.eq ~show:str (show_c (H.client_of_net (net ()))) "error trust store: not installed (call Https.install at startup)");
    Run.eq ~show:str (Testlib.abort_of (fun () -> Eio_main.run (fun env -> H.install_anchors env []))) "nl: Https.install_anchors: no certificate");
  Run.register "https-rt: tls: an unframed body ended by close_notify is Done; a bare FIN is Closed eof; the cap holds" (fun () ->
    let host = H.origin_lit "https://https-test" in
    let unframed = ok_head ^ "\r\nab" in
    let go ~notify req = show_outcome (tls_send ~server:(tls_answer ~notify unframed) req) in
    let post () = H.post host [ "x" ] ~content_type:"t" "b" in
    Run.eq ~show:str (go ~notify:true (H.get host [ "x" ])) "Done 200 \"ab\"";
    Run.eq ~show:str (go ~notify:true (post ())) "Done 200 \"ab\"";
    Run.eq ~show:str (go ~notify:false (H.get host [ "x" ])) "Refused Closed eof";
    Run.eq ~show:str (go ~notify:false (post ())) "Unknown Closed eof";
    Run.eq ~show:str (go ~notify:true (H.get host [ "x" ] |> H.with_max_body 1)) "Refused Too_large 1";
    Run.eq ~show:str (go ~notify:true (post () |> H.with_max_body 1)) "Unknown Too_large 1";
    (* a framed body is unaffected by the missing close_notify *)
    Run.eq ~show:str (show_outcome (tls_send ~server:(tls_answer ~notify:false (ok_head ^ cl 2 ^ "\r\nab")) (H.get host []))) "Done 200 \"ab\"");
  (* the last data record and close_notify reach the client in ONE raw write (the server's TLS output is
     held, then flushed at once); the read still ends clean *)
  Run.register "https-rt: tls: the last data record and close_notify in one raw write is Done" (fun () ->
    let host = H.origin_lit "https://https-test" in
    let records = ref 0 in
    let combined answer (srv : H.conn) =
      let hold = ref false and buf = Buffer.create 256 in
      let wrapped : H.conn = Eio.Resource.T ({ Hold.raw = srv; hold; buf }, hold_handler) in
      let cert, key = Lazy.force good in
      let cfg = Result.get_ok (Tls.Config.server ~certificates:(`Single ([ cert ], key)) ()) in
      let t = Tls_eio.server_of_flow cfg wrapped in
      let ic = Eio.Buf_read.of_flow ~max_size:65536 t in
      let rec head () = match W.Wire.crlf_line ic with "" -> () | _ -> head () in
      head ();
      hold := true;
      Eio.Flow.copy_string answer t;
      Eio.Flow.shutdown t `Send;
      hold := false;
      let bytes = Buffer.contents buf in
      (* the TLS records in the held bytes: 5-byte headers, big-endian lengths *)
      let rec count off n = if off + 5 > String.length bytes then n else count (off + 5 + (Char.code bytes.[off + 3] lsl 8) + Char.code bytes.[off + 4]) (n + 1) in
      records := count 0 0;
      Eio.Flow.single_write srv [ Cstruct.of_string bytes ] |> ignore;
      Eio.Flow.shutdown srv `Send
    in
    let unframed = ok_head ^ "\r\nab" in
    Run.eq ~show:str (show_outcome (tls_send ~server:(combined unframed) (H.get host [ "x" ]))) "Done 200 \"ab\"";
    if !records < 2 then failwith (Printf.sprintf "one write held %d records, expected data and close_notify" !records);
    Run.eq ~show:str (show_outcome (tls_send ~server:(combined unframed) (H.post host [ "x" ] ~content_type:"t" "b"))) "Done 200 \"ab\"");
  (* ---------- get_url_opt ---------- *)
  Run.register "https-rt: get_url_opt: targets are Uri.path_and_query (the cohttp oracle)" (fun () ->
    let urls =
      [ "https://static.example.com/list?name=Alpha+Beta:size@10;20&mode=wide";
        "https://static.example.com/list2?name=A+B:kind,size@0,10;1,20&mode=wide";
        "https://static.example.com/list?name=alpha|beta";
        "https://static.example.com/list?name=Gamma Delta";
        "https://static.example.com/list?name=A%20B";
        "https://static.example.com/f/sample/v1/Q2xzN0aBcDeFgH1jK.bin";
        "https://static.example.com/list?name=X&set=one,one-b";
        "https://static.example.com/./a/../list?name=Y";
        "https://static.example.com";
        "https://static.example.com/";
        "https://static.example.com?name=Z";
        "https://Static.Example.COM/List?Name=Q";
        "https://static.example.com:8443/list?name=P";
        "https://static.example.com/list?";
        "https://static.example.com/list?a=1&a=2";
        "https://static.example.com/list?x=%41%zz";
        "https://static.example.com/~user/list";
        "https://static.example.com/a;b/c";
        "https://img.example.com/0/0/0.png";
        "https://a.img.example.com/0/0/0.png";
        "https://img.example.com/v1/x/set/256/0/0/0@2x?access=pub";
        "https://img.example.com/{z}/{x}/{y}.png";
        "https://img.example.com/0/0/0.png?lang=en&scale=2";
        "https://img.example.com/a b/c.png";
        "https://img.example.com/a+b/c.png";
        "https://img.example.com/%2F/x.png";
        "https://img.example.com/x.png?q=\"quoted\"";
        "https://img.example.com/x.png?q=<a>";
        "https://img.example.com:443/1/2/3.png";
        "https://t-1.example.com/1/2/3.webp" ]
    in
    List.iter
      (fun u ->
        match H.get_url_opt u with
        | None -> failwith ("refused: " ^ u)
        | Some r ->
            let pq = Uri.path_and_query (Uri.of_string u) in
            let pq = if pq = "" then "/" else pq in
            Run.eq ~show:str (H.test_request_line r) ("GET " ^ pq ^ " HTTP/1.1"))
      urls;
    Run.eq ~show:(Option.value ~default:"None") (Option.map H.test_request_line (H.get_url_opt "https://a.example.com")) (Some "GET / HTTP/1.1");
    (* the host header and the bytes on the wire *)
    let r = Option.get (H.get_url_opt "https://Img.Example.com:8443/a b?q=1") in
    let o, out = over ~req:r (ok_head ^ cl 2 ^ "\r\nok") in
    Run.eq ~show:str (show_outcome o) "Done 200 \"ok\"";
    if not (String.starts_with ~prefix:"GET /a%20b?q=1 HTTP/1.1\r\nhost: img.example.com:8443\r\n" out) then failwith out;
    (* with_param after the URL's own query, or as the first *)
    let line u = H.test_request_line (H.with_param "k" "v w" (Option.get (H.get_url_opt u))) in
    Run.eq ~show:str (line "https://a.example.com/x?y=1") "GET /x?y=1&k=v%20w HTTP/1.1";
    Run.eq ~show:str (line "https://a.example.com/x") "GET /x?k=v%20w HTTP/1.1";
    Run.eq ~show:str (line "https://a.example.com") "GET /?k=v%20w HTTP/1.1");
  Run.register "https-rt: get_url_opt: refusals, CTL and DEL, a 2000-input no-raise grid" (fun () ->
    let refused =
      [ "http://a.example.com/x"; "ftp://a.example.com/x"; "//a.example.com/x"; "https:a.example.com/x";
        "https://u@a.example.com/"; "https://u:p@a.example.com/"; "https://a.example.com/x#f"; "https://a.example.com/#";
        "https://127.0.0.1/x"; "https://[::1]/x"; "https:///x"; "https://"; "https://a.example.com:0/";
        "https://a.example.com:65536/"; "https://a.example.com:8a/x"; "https://a.example.com:-1/";
        "https://a.example.com:443:1/x"; "https://a\\@b"; "https://-a.example.com/"; "https://a..example.com/";
        "https://a.example.com/x\ny"; "https://a.example.com/x\ry"; "https://a.example.com/\x00"; "\thttps://a.example.com/";
        "https://a.example.com/x\x7f"; "https://a.example.com/x\x1f"; ""; "not a url";
        (* a colon with no port Uri reads *)
        "https://a.example.com:/x"; "https://a.example.com:"; "https://a.example.com:4611686018427387904/";
        "https://a.example.com:99999999999999999999999/x"; "https://a.example.com:?q" ]
    in
    List.iter (fun u -> if H.get_url_opt u <> None then failwith (Printf.sprintf "accepted %S" u)) refused;
    let st = Random.State.make [| 1 |] in
    let alphabet = "https://:/?#@[]%.-_aZ09\\ +;&=~" in
    for _ = 1 to 2000 do
      let n = Random.State.int st 40 in
      let s =
        String.init n (fun _ ->
            if Random.State.int st 8 = 0 then Char.chr (Random.State.int st 256)
            else alphabet.[Random.State.int st (String.length alphabet)])
      in
      let s = if Random.State.bool st then "https://" ^ s else s in
      match H.get_url_opt s with
      | None -> ()
      | Some r -> if H.request_refusal r <> None then failwith (Printf.sprintf "admitted but refused at send: %S" s)
      | exception e -> failwith (Printf.sprintf "%S raised %s" s (Printexc.to_string e))
    done);
  (* ---------- Nl_rt.Json_basic ---------- *)
  Run.register "https-rt: Json_basic: view/make, big int refused, duplicate key first, to_safe" (fun () ->
    let module J = Nl_rt.Json_basic in
    let j = Result.get_ok (J.from_string {|{"a":[1,2.5,"s",true,null],"a":2,"b":{"c":"d"}}|}) in
    let back = J.make (J.view j) in
    Run.eq ~show:str (Yojson.Basic.to_string back) (Yojson.Basic.to_string j);
    Run.eq ~show:str (match Option.map J.view (J.field_opt "a" j) with Some (J.List l) -> string_of_int (List.length l) | _ -> "-") "5";
    Run.eq ~show:(Option.value ~default:"-") (Option.bind (J.field_opt "b" j) (J.field_opt "c") |> Fun.flip Option.bind J.string_opt) (Some "d");
    Run.eq ~show:str (match J.field_opt "a" (J.make (J.Int 1)) with None -> "none" | Some _ -> "some") "none";
    Run.eq ~show:str (match J.string_opt (J.make (J.Int 1)) with None -> "none" | Some _ -> "some") "none";
    Run.eq ~show:str (match J.items_opt (J.make (J.String "x")) with None -> "none" | Some _ -> "some") "none";
    (match J.from_string "{\"n\":123456789012345678901234567890}" with Ok _ -> failwith "big int accepted" | Error _ -> ());
    (match J.from_string "{" with Ok _ -> failwith "accepted" | Error _ -> ());
    Run.eq ~show:str (Yojson.Safe.to_string (J.to_safe j)) (Yojson.Basic.to_string j));
  (* ---------- the test client outside the test mark ---------- *)
  Run.register "https-rt: test_client aborts outside the test mark" (fun () ->
    if Nl_rt.under_test () || Sys.getenv_opt "NL_TEST_CHILD" = Some "1" then failwith "the unit runner carries the test mark";
    let m = Testlib.abort_of (fun () -> H.test_client hello) in
    Run.eq ~show:str m "nl: Https.Test.client: only under nl test");
  (* ---------- the nl-level fixtures (test-io; nl test sets the test mark in its child) ---------- *)
  let fixture name passed =
    Run.register (Printf.sprintf "https-rt: fixture %s.nl runs (nl test)" name) (fun () ->
      let root = Run.repo_root () in
      let exe = Filename.concat root "nl/_build/default/bin/main.exe" in
      let file = Filename.concat root ("nl/tests/unit/prelude/" ^ name ^ ".nl") in
      let argv = [| exe; "test"; "--seed"; "1"; "--format"; "json"; file |] in
      let ((o, _, e) as p) = Unix.open_process_args_full exe argv (Unix.environment ()) in
      let out = In_channel.input_all o and err = In_channel.input_all e in
      let code = match Unix.close_process_full p with Unix.WEXITED n -> n | _ -> -1 in
      if code <> 0 then failwith (Printf.sprintf "nl test exited %d:\n%s%s" code out err);
      Run.contains out (Printf.sprintf {|"passed":%d|} passed);
      Run.contains out {|"failed":0|})
  in
  fixture "https-json-post" 4;
  fixture "https-get-path" 6;
  fixture "https-text-post" 5;
  fixture "https-install" 1
