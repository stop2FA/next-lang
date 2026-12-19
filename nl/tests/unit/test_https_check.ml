(* the https pass (Https_check): the literal rule at argument 1 of Https.origin,
   Https.with-header and Https.with-secret-header, the origin grammar shared with the runtime (one literal table), the
   header-name rules, the roots it walks (a parameter default included), and the forbidden TLS shim heads and paths. *)

module C = Nl.Https_check

let show = String.concat ","
let errs src = List.filter Nl.Diag.is_error (Testlib.diags src)
let codes src = List.map Nl.Diag.code (errs src)
let shown (c, m) = c ^ ": " ^ m

let one src =
  match errs src with
  | [ d ] -> (d.code, d.message)
  | ds -> failwith ("expected one diagnostic, got " ^ show (List.map (fun (d : Nl.Diag.t) -> d.code ^ ": " ^ d.message) ds))

(* the source text under the diagnostic's primary span *)
let at src = match errs src with [ d ] -> let s = d.primary.span in String.sub src s.start.off (s.stop.off - s.start.off) | _ -> "?"

let lit s =
  let b = Buffer.create 16 in
  String.iter (function '\\' -> Buffer.add_string b "\\\\" | '"' -> Buffer.add_string b "\\\"" | c -> Buffer.add_char b c) s;
  "\"" ^ Buffer.contents b ^ "\""

let origin_of s = Printf.sprintf "(val o : Https.origin (Https.origin %s))\n" (lit s)
let base = "(Https.get (Https.origin \"https://api.example.com\") [])"
let header_of f name = Printf.sprintf "(val r : Https.request (Https.%s %s %s %s))\n" f (lit name) (if f = "with-header" then "\"v\"" else "(Secret.of-string (String.make 3 'k'))") base

let m_non_origin = "the argument of Https.origin must be a string literal at the call: it is checked with the file"
let m_non_header f = Printf.sprintf "the header name of Https.%s must be a string literal at the call" f

let init () =
  Run.register "https-check: literal origins and header names are accepted" (fun () ->
    Run.eq ~show (codes (origin_of "https://api.example.com")) [];
    Run.eq ~show (codes (origin_of "https://API.Example.com:8443")) [];
    Run.eq ~show (codes (header_of "with-header" "X-Trace")) [];
    Run.eq ~show (codes (header_of "with-header" "content-type")) [];
    Run.eq ~show (codes (header_of "with-header" "User-Agent")) [];
    Run.eq ~show (codes (header_of "with-secret-header" "x-api-key")) [];
    (* the credential names are admitted through the secret builder only *)
    List.iter (fun n -> Run.eq ~show (codes (header_of "with-secret-header" n)) []) [ "authorization"; "Proxy-Authorization"; "cookie" ]);
  Run.register "https-check: a non-literal origin through a let, a parameter, a concatenation" (fun () ->
    let src = "(val o : Https.origin (let ((s \"https://a.example.com\")) (Https.origin s)))\n" in
    Run.eq ~show:shown (one src) ("https/non-literal-origin", m_non_origin);
    Run.eq ~show:Fun.id (at src) "s";
    let src = "(fn f ((s : string)) : Https.origin (Https.origin s))\n" in
    Run.eq ~show:shown (one src) ("https/non-literal-origin", m_non_origin);
    let src = "(fn f ((h : string)) : Https.origin (Https.origin (^ \"https://\" h)))\n" in
    Run.eq ~show:shown (one src) ("https/non-literal-origin", m_non_origin);
    (match errs src with
     | [ d ] ->
         Run.eq ~show (List.map (fun (x : Nl.Diag.fix) -> x.title) d.fixes)
           [ "an origin from configuration goes through Https.origin-of-config?, which returns an option" ]
     | _ -> failwith "one"));
  Run.register "https-check: Https.origin passed as a value, a parameter default included" (fun () ->
    let src = "(fn f ((s : string) (?mk : (-> string Https.origin) = Https.origin) (u : unit)) : Https.origin (mk s))\n" in
    Run.eq ~show:shown (one src) ("https/non-literal-origin", m_non_origin);
    Run.eq ~show:Fun.id (at src) "Https.origin";
    let src = "(val mk : (-> string Https.origin) Https.origin)\n" in
    Run.eq ~show:shown (one src) ("https/non-literal-origin", m_non_origin);
    (* in a module, through mentions *)
    let src = "(module M (fn f ((s : string) (?mk : (-> string Https.origin) = Https.origin) (u : unit)) : Https.origin (mk s)))\n" in
    Run.eq ~show (codes src) [ "https/non-literal-origin" ]);
  Run.register "https-check: every refused origin category is https/bad-origin with the parser's text" (fun () ->
    List.iter
      (fun (s, why) ->
        Run.eq ~show:shown (one (origin_of s)) ("https/bad-origin", "the origin literal is refused: " ^ why);
        Run.eq ~show:Fun.id (at (origin_of s)) (lit s))
      [ ("http://api.example.com", "scheme must be https"); ("https://u@h", "userinfo not allowed"); ("https://h/x", "path not allowed");
        ("https://h?x", "query not allowed"); ("https://h#f", "fragment not allowed"); ("https://a.b.", "host: trailing dot");
        ("https://a..b", "host: empty label"); ("https://127.1", "host: IP literal not allowed"); ("https://[::1]", "host: IP literal not allowed");
        ("https://0x7f.1", "host: IP literal not allowed"); ("https://h:0", "port must be 1..65535"); ("https://-a.b", "host: label starts or ends with a hyphen");
        ("https://a_b.c", "host: byte outside letters, digits and hyphen"); ("https://", "host: empty") ];
    match errs (origin_of "http://x") with
    | [ d ] ->
        Run.eq ~show (List.map (fun (x : Nl.Diag.fix) -> x.title) d.fixes)
          [ "write https://host or https://host:port with a DNS name: no path, query, userinfo or IP literal" ]
    | _ -> failwith "one");
  (* one literal table, fed through the check and through origin-of-config? at run time *)
  Run.register "https-check: the shared literal table: the check and the runtime agree" (fun () ->
    Run.eq (List.length Test_https.origin_rows >= 25) true;
    List.iter
      (fun (s, want) ->
        let accepted = codes (origin_of s) = [] in
        let runtime = Option.is_some (Nl_rt_https.origin_opt s) in
        Run.eq ~show:(fun (s, a, r) -> Printf.sprintf "%S check %b runtime %b" s a r) (s, accepted, runtime) (s, runtime, runtime);
        Run.eq ~show:(fun (s, a) -> Printf.sprintf "%S check %b" s a) (s, accepted) (s, String.starts_with ~prefix:"ok " want))
      Test_https.origin_rows);
  Run.register "https-check: owned header names, case-insensitively" (fun () ->
    List.iter
      (fun n ->
        let src = header_of "with-header" n in
        Run.eq ~show:shown (one src) ("https/owned-header", "Https.with-header may not set the header " ^ String.lowercase_ascii n);
        Run.eq ~show:Fun.id (at src) (lit n))
      [ "Host"; "content-length"; "Transfer-Encoding"; "connection"; "accept-encoding"; "Authorization"; "proxy-authorization"; "Cookie" ];
    List.iter
      (fun n ->
        Run.eq ~show:shown (one (header_of "with-secret-header" n)) ("https/owned-header", "Https.with-secret-header may not set the header " ^ n))
      [ "host"; "content-length"; "transfer-encoding"; "connection"; "accept-encoding"; "content-type"; "user-agent" ];
    Run.eq ~show (codes (header_of "with-secret-header" "Content-Type")) [ "https/owned-header" ];
    let hint src = match errs src with [ d ] -> List.map (fun (x : Nl.Diag.fix) -> x.title) d.fixes | _ -> [] in
    Run.eq ~show (hint (header_of "with-header" "authorization")) [ "send a credential with Https.with-secret-header or Https.with-bearer" ];
    Run.eq ~show (hint (header_of "with-secret-header" "user-agent"))
      [ "content-type and user-agent are not secret: set them with Https.with-header" ];
    Run.eq ~show (hint (header_of "with-header" "host"))
      [ "the client writes host, content-length, transfer-encoding, connection and accept-encoding itself" ]);
  Run.register "https-check: a header name that is not a token is https/bad-header" (fun () ->
    List.iter
      (fun (n, shown_n) ->
        Run.eq ~show:shown (one (header_of "with-header" n)) ("https/bad-header", Printf.sprintf "the header name \"%s\" is not an HTTP token" shown_n);
        Run.eq ~show (codes (header_of "with-secret-header" n)) [ "https/bad-header" ])
      [ ("", ""); ("x y", "x y"); ("a:b", "a:b"); ("x\n", "x\\n"); ("caf\xc3\xa9", "caf\\195\\169");
        (* the name as written, not lowercased *)
        ("X Y", "X Y"); ("Caf\xc3\xa9", "Caf\\195\\169") ];
    let long = String.make 200 '(' in
    match errs (header_of "with-header" long) with [ d ] -> Run.eq (String.length d.message <= 120) true | _ -> failwith "one");
  Run.register "https-check: a non-literal header name, and a header builder passed as a value" (fun () ->
    let src = "(fn f ((n : string) (r : Https.request)) : Https.request (Https.with-header n \"v\" r))\n" in
    Run.eq ~show:shown (one src) ("https/non-literal-header", m_non_header "with-header");
    Run.eq ~show:Fun.id (at src) "n";
    let src = "(fn f ((n : string) (s : Secret.t) (r : Https.request)) : Https.request (Https.with-secret-header (String.lowercase_ascii n) s r))\n" in
    Run.eq ~show:shown (one src) ("https/non-literal-header", m_non_header "with-secret-header");
    let src = "(val h : (-> string string Https.request Https.request) Https.with-header)\n" in
    Run.eq ~show:shown (one src) ("https/non-literal-header", m_non_header "with-header");
    (* a partial application keeps argument 1 *)
    Run.eq ~show (codes "(val h : (-> string Https.request Https.request) (Https.with-header \"x-a\"))\n") [];
    Run.eq ~show (codes "(val h : (-> string Https.request Https.request) (Https.with-header \"Host\"))\n") [ "https/owned-header" ]);
  Run.register "https-check: the header value and the other builders take any expression" (fun () ->
    let src =
      "(fn f ((v : string) (p : string) (o : Https.origin)) : Https.request\n\
      \  (Https.with-param p v (Https.with-header \"x-v\" v (Https.post o [ p ] ~content_type:v v))))\n"
    in
    Run.eq ~show (codes src) []);
  Run.register "https-check: every message is at most 120 bytes; the tchar set is the runtime's" (fun () ->
    List.iter (fun m -> Run.eq ~show:Fun.id (if String.length m <= 120 then "" else m) "")
      [ m_non_origin; m_non_header "with-secret-header"; "Https.with-secret-header may not set the header transfer-encoding";
        "the origin literal is refused: host: byte outside letters, digits and hyphen" ];
    for i = 0 to 255 do
      let c = Char.chr i in
      Run.eq ~show:(fun b -> Printf.sprintf "byte %d: %b" i b) (C.is_tchar c) (Nl_rt_web.Wire.is_tchar c)
    done);
  Run.register "https-check: the codes are registered in phase https" (fun () ->
    List.iter
      (fun c ->
        let p, s, e = Nl.Codes.lookup c in
        Run.eq (p = Nl.Codes.Https && s = Nl.Codes.Error && e <> "") true;
        Run.eq ~show:Fun.id (Nl.Codes.phase_of_code c) "https")
      [ "https/non-literal-origin"; "https/bad-origin"; "https/non-literal-header"; "https/bad-header"; "https/owned-header" ]);
  (* the gate itself, asserted directly *)
  Run.register "https-check: mentions is true only when a root references one of the three" (fun () ->
    let m src = C.mentions (Testlib.tast_file ~name:"t" src) in
    Run.eq (m "(fn f ((r : Https.response)) : int (Https.status-of r))\n") false;
    Run.eq (m "(val o : Https.origin (Https.origin \"https://a.example.com\"))\n") true;
    (* a bare reference is always an error, so no typed file carries one; the "passed as a value" rows above show the
       pass walks such a file (their diagnostic comes only from the walk) *)
    Run.eq (m "(val h : (-> string Https.request Https.request) (Https.with-header \"x-a\"))\n") true;
    Run.eq (m (header_of "with-secret-header" "x-k")) true;
    Run.eq (m "(test \"t\" (= (Https.Test.request-line (Https.with-header \"x-a\" \"v\" (Https.get (Https.origin \"https://a.example.com\") []))) \"\"))\n") true);
  (* the walker reaches a test body, a lambda, a match arm and an if branch *)
  Run.register "https-check: non-literal origins in a test, a lambda, a match arm, an if; a bare with-secret-header" (fun () ->
    List.iter
      (fun src -> Run.eq ~show:shown (one src) ("https/non-literal-origin", m_non_origin))
      [ "(test \"t\" (let ((s \"https://a.example.com\")) (= (Https.host-of (Https.origin s)) \"a.example.com\")))\n";
        "(fn f ((hs : (list string))) : (list Https.origin) (List.map (lambda ((h : string)) (Https.origin h)) hs))\n";
        "(fn f ((o : (option string))) : Https.origin (Https.origin (match o ((Some s) s) (None \"https://a.example.com\"))))\n";
        "(fn f ((b : bool) (s : string)) : Https.origin (if b (Https.origin s) (Https.origin \"https://a.example.com\")))\n" ];
    let src = "(val h : (-> string Secret.t Https.request Https.request) Https.with-secret-header)\n" in
    Run.eq ~show:shown (one src) ("https/non-literal-header", m_non_header "with-secret-header");
    Run.eq ~show:Fun.id (at src) "Https.with-secret-header");
  (* one header-name table, read by the check and by the runtime builders *)
  Run.register "https-check: the check's header refusals are the runtime builders' refusals" (fun () ->
    let names =
      [ "host"; "Content-Length"; "transfer-encoding"; "Connection"; "accept-encoding"; "authorization"; "Proxy-Authorization"; "cookie";
        "content-type"; "User-Agent"; "x-trace"; "X-Api-Key"; "accept"; "if-none-match"; "x_y"; "x y"; "a:b"; ""; "caf\xc3\xa9"; "x\n" ]
    in
    Run.eq (List.length names >= 15) true;
    let base = Nl_rt_https.get (Nl_rt_https.origin_lit "https://api.example.com") [] in
    List.iter
      (fun (f, rt) ->
        List.iter
          (fun n ->
            let check = codes (header_of f n) = [] in
            let runtime = Nl_rt_https.request_refusal (rt n base) = None in
            Run.eq ~show:(fun (f, n, c, r) -> Printf.sprintf "%s %S check %b runtime %b" f n c r) (f, n, check, runtime) (f, n, runtime, runtime))
          names)
      [ ("with-header", fun n r -> Nl_rt_https.with_header n "v" r); ("with-secret-header", fun n r -> Nl_rt_https.with_secret_header n "k" r) ])

(* ---------- the forbidden TLS shim heads and client paths ---------- *)

let nli_diags files =
  let d = Testlib.temp_dir "nl-hc" "" in
  List.iter (fun (n, c) -> Out_channel.with_open_bin (Filename.concat d n) (fun oc -> output_string oc c)) files;
  let prog = List.assoc "t.nl" files in
  List.filter Nl.Diag.is_error (snd (Testlib.run ~send:true ~file:(Filename.concat d "t.nl") prog))

let nli_codes nli = List.map (fun (d : Nl.Diag.t) -> (d.code, d.message)) (nli_diags [ ("x.nli", nli); ("t.nl", "(import X (ocaml \"x.nli\"))\n") ])
let m_tls what = what ^ " is not importable; outbound HTTPS goes through Https, whose origins and header names are checked"

let init_heads () =
  Run.register "https-check: a user .nli may not shim a TLS head or a client path" (fun () ->
    List.iter
      (fun (shim, what) ->
        Run.eq ~show:(fun l -> show (List.map shown l)) (nli_codes (Printf.sprintf "(val f : (-> int int) (shim %S))\n" shim)) [ ("send/forbidden-import", m_tls what) ])
      [ ("Nl_rt_https.origin_opt", "Nl_rt_https.origin_opt"); ("Nl_rt_tls.ensure_rng", "Nl_rt_tls.ensure_rng"); ("Tls.Config.client", "Tls.Config.client");
        ("Tls_eio.client_of_flow", "Tls_eio.client_of_flow"); ("X509.Authenticator.null", "X509.Authenticator.null"); ("Ca_certs.authenticator", "Ca_certs.authenticator");
        ("Mirage_crypto_rng.generate", "Mirage_crypto_rng.generate"); ("Mirage_crypto_rng_unix.use_default", "Mirage_crypto_rng_unix.use_default");
        ("Cohttp_eio.Client.get", "Cohttp_eio.Client.get"); ("Cohttp_lwt_unix.Client.get", "Cohttp_lwt_unix.Client.get");
        ("Nl_rt_tds.Tds_tls.wrap", "Nl_rt_tds.Tds_tls.wrap"); ("Nl_rt_tds__Tds_tls.wrap", "Nl_rt_tds.Tds_tls.wrap");
        (* the installed and well-known TLS-client libraries, and Cohttp_async.Client *)
        ("Ssl.open_connection", "Ssl.open_connection"); ("Async_ssl.connect", "Async_ssl.connect"); ("Lwt_ssl.ssl_connect", "Lwt_ssl.ssl_connect");
        ("Tls_lwt.connect", "Tls_lwt.connect"); ("Tls_async.connect", "Tls_async.connect"); ("Tls_mirage.client_of_flow", "Tls_mirage.client_of_flow");
        ("Conduit_lwt_unix.connect", "Conduit_lwt_unix.connect"); ("Conduit_async.connect", "Conduit_async.connect");
        ("Conduit_lwt_tls.Client.connect", "Conduit_lwt_tls.Client.connect"); ("Cohttp_async.Client.get", "Cohttp_async.Client.get") ];
    (* a type shim too *)
    Run.eq ~show:(fun l -> show (List.map shown l)) (nli_codes "(type a opaque (shim \"X509.Authenticator.t\"))\n")
      [ ("send/forbidden-import", m_tls "X509.Authenticator.t") ];
    let title nli = match nli_diags [ ("x.nli", nli); ("t.nl", "(import X (ocaml \"x.nli\"))\n") ] with
      | [ d ] -> String.concat "|" (List.map (fun (x : Nl.Diag.fix) -> x.title) d.fixes)
      | ds -> failwith (show (List.map Nl.Diag.code ds))
    in
    Run.eq ~show:Fun.id (title "(val f : (-> int int) (shim \"Tls_eio.client_of_flow\"))\n")
      "use the prelude Https (Https.origin on a literal, Https.install at startup, Https.client-of-net, Https.send)");
  (* get-url? is the run-time escape, so no https/* diagnostic fires on it (literal or not);
     clause (f) of the provenance audit (11 §6) still refuses a user .nli val building a request from a string *)
  Run.register "https-check: Https.get-url? draws no https diagnostic; a user (-> string Https.request) still needs the audit" (fun () ->
    Run.eq ~show (codes "(fn tile ((s : string)) : (option Https.request) (Https.get-url? s))\n") [];
    Run.eq ~show (codes "(val r : (option Https.request) (Https.get-url? \"https://a.example.com/x\"))\n") [];
    Run.eq ~show (List.map fst (nli_codes "(val mk : (-> string Https.request))\n")) [ "nli/provenance-audit" ];
    Run.eq ~show (List.map fst (nli_codes "(val mk : (-> string Https.request) (audit \"reviewed\"))\n")) []);
  Run.register "https-check: the cohttp server surface and Nl_rt_tds stay shimmable" (fun () ->
    List.iter
      (fun shim -> Run.eq ~show:(fun l -> show (List.map shown l)) (nli_codes (Printf.sprintf "(val f : (-> int int) (shim %S))\n" shim)) [])
      [ "Cohttp_eio.Server.run"; "Cohttp.Request.uri"; "Http.Header.get"; "Httpaf.Server.x"; "Nl_rt_tds.connect"; "Nl_rt_web.serve";
        "Cohttp_lwt.Body.x"; "Tlsx.f"; "Mylib.Tls.f" ])
