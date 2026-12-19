(* the shared TLS helpers in nl_rt.tls; in memory only, no network, no trust-store file *)
let show_peer = function
  | Ok (`Host h) -> "host " ^ Domain_name.to_string h
  | Ok (`Ip ip) -> "ip " ^ Ipaddr.to_string ip
  | Error e -> "error " ^ e

let pem_of cert = X509.Certificate.encode_pem cert

let init () =
  Run.register "tls: peer_of_string: host name, IP literals, root names refused" (fun () ->
    let p s = show_peer (Nl_rt_tls.peer_of_string s) in
    Run.eq ~show:Fun.id (p "db.example.com") "host db.example.com";
    Run.eq ~show:Fun.id (p "10.0.0.7") "ip 10.0.0.7";
    Run.eq ~show:Fun.id (p "::1") "ip ::1";
    Run.eq ~show:Fun.id (p "") "error peer name \"\": not a host name or IP address";
    Run.eq ~show:Fun.id (p ".") "error peer name \".\": not a host name or IP address";
    if not (String.starts_with ~prefix:"error peer name \"a b\": " (p "a b")) then failwith (p "a b"));
  Run.register "tls: ensure_rng is idempotent and safe from two domains at once" (fun () ->
    let last_fork = "rt: Quota spend is atomic across domains" in
    let rt_selected = match Sys.getenv_opt "NL_TEST_ONLY" with Some p when p <> "" -> String.starts_with ~prefix:p last_fork | _ -> true in
    if rt_selected && not !Testlib.forks_done then failwith "test_rt fork tests must run before any Domain.spawn";
    let work () = for _ = 1 to 100 do Nl_rt_tls.ensure_rng () done in
    let ds = [ Domain.spawn work; Domain.spawn work ] in
    List.iter Domain.join ds;
    Nl_rt_tls.ensure_rng ();
    Nl_rt_tls.ensure_rng ();
    (* a generator is installed: the probe no longer raises *)
    ignore (Mirage_crypto_rng.default_generator ());
    Run.eq ~show:string_of_int (String.length (Mirage_crypto_rng.generate 16)) 16);
  Run.register "tls: anchors_of_pem: one certificate, garbage, a bundle with one bad entry" (fun () ->
    let cert, _ = Lazy.force Tds_fake.test_cert in
    let pem = pem_of cert in
    let ok = function Ok _ -> "ok" | Error e -> "error " ^ e in
    Run.eq ~show:Fun.id (ok (Nl_rt_tls.anchors_of_pem pem)) "ok";
    Run.eq ~show:Fun.id (ok (Nl_rt_tls.anchors_of_pem "not a pem bundle")) "error trust store: no anchors";
    Run.eq ~show:Fun.id (ok (Nl_rt_tls.anchors_of_pem "")) "error trust store: no anchors";
    let bad = "-----BEGIN CERTIFICATE-----\nAAAA\n-----END CERTIFICATE-----\n" in
    Run.eq ~show:Fun.id (ok (Nl_rt_tls.anchors_of_pem (bad ^ pem))) "ok";
    Run.eq ~show:Fun.id (ok (Nl_rt_tls.anchors_of_pem bad)) "error trust store: no anchors";
    (* exactly one entry of the bundle decodes: that one is the anchor *)
    let count = X509.Certificate.fold_decode_pem_multiple (fun n -> function Ok _ -> n + 1 | Error _ -> n) 0 (bad ^ pem) in
    Run.eq ~show:string_of_int count 1);
  Run.register "tls: certs_of_pem: bundle order, garbage skipped, none is the anchors error" (fun () ->
    let cert, _ = Lazy.force Tds_fake.test_cert in
    let pem = pem_of cert in
    let bad = "-----BEGIN CERTIFICATE-----\nAAAA\n-----END CERTIFICATE-----\n" in
    let n = function Ok l -> string_of_int (List.length l) | Error e -> "error " ^ e in
    Run.eq ~show:Fun.id (n (Nl_rt_tls.certs_of_pem pem)) "1";
    Run.eq ~show:Fun.id (n (Nl_rt_tls.certs_of_pem (pem ^ bad ^ pem))) "2";
    Run.eq ~show:Fun.id (n (Nl_rt_tls.certs_of_pem bad)) "error trust store: no anchors";
    Run.eq ~show:Fun.id (n (Nl_rt_tls.certs_of_pem "")) "error trust store: no anchors";
    match Nl_rt_tls.certs_of_pem pem with
    | Ok [ c ] -> Run.eq ~show:Fun.id (X509.Certificate.encode_pem c) pem
    | _ -> failwith "one certificate")
