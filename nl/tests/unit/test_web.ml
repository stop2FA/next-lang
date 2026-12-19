(* the Web runtime nl_rt.web and its prelude web.nli.
   Nothing connects: serve_flow runs over Unix.socketpair (imported into Eio as test_sql_io does), serve_stdio over
   two Eio pipes in-process (never fork: the full suite has spawned domains); never a TCP port. *)

module W = Nl_rt_web

let showl l = "[" ^ String.concat "; " l ^ "]"
let showp l = "[" ^ String.concat "; " (List.map (fun (k, v) -> Printf.sprintf "%S=%S" k v) l) ^ "]"
let has hay needle = try ignore (Str.search_forward (Str.regexp_string needle) hay 0); true with Not_found -> false
let contains hay needle = if not (has hay needle) then failwith (Printf.sprintf "missing %S in:\n%s" needle hay)
let lacks hay needle = if has hay needle then failwith (Printf.sprintf "unexpected %S in:\n%s" needle hay)

let parse ?(meth = W.Get) ?(http11 = true) ?(headers = [ ("Host", "h") ]) target =
  W.parse_request ~meth ~target ~http11 ~headers ~body:""

let path_of t = match parse t with Some r -> Some r.W.path | None -> None
let show_path = function Some p -> showl p | None -> "400"

(* the number of times [needle] occurs in [hay] *)
let count hay needle =
  let n = String.length needle in
  let rec go i k = match Str.search_forward (Str.regexp_string needle) hay i with j -> go (j + n) (k + 1) | exception Not_found -> k in
  go 0 0

(* one connection: [input] written by a client fiber (then its send side shut), [serve_flow] on the other end of a
   socketpair; returns everything the client read until the server side closed *)
let exchange_env ?max_body ?on_error ?test_mark ?(aborted = ref None) ?(shut_first = true) (mk : Eio_unix.Stdenv.base -> W.handler) input =
  let a, b = Unix.socketpair Unix.PF_UNIX Unix.SOCK_STREAM 0 in
  Eio_main.run @@ fun env ->
  let handler = mk (env :> Eio_unix.Stdenv.base) in
  Eio.Switch.run @@ fun sw ->
  let srv = Eio_unix.Net.import_socket_stream ~sw ~close_unix:true a in
  let cli = Eio_unix.Net.import_socket_stream ~sw ~close_unix:true b in
  let out = ref "" in
  Eio.Fiber.both
    (fun () ->
      (try W.serve_flow ?max_body ?on_error ?test_mark (srv :> Eio.Flow.source_ty Eio.Resource.t) (srv :> Eio.Flow.sink_ty Eio.Resource.t) handler
       with Nl_rt.Aborted m -> aborted := Some m);
      try Eio.Flow.shutdown srv `All with Eio.Io _ -> ())
    (fun () ->
      (* a refused request may be closed before all of it is written: the reply is still read *)
      (try Eio.Flow.copy_string input cli with Eio.Io _ -> ());
      (* [shut_first] false: the client reads the reply before it shuts its send side (the lingering close) *)
      if shut_first then (try Eio.Flow.shutdown cli `Send with Eio.Io _ -> ());
      out := Eio.Buf_read.(parse_exn take_all) ~max_size:10_000_000 cli;
      if not shut_first then try Eio.Flow.shutdown cli `Send with Eio.Io _ -> ());
  !out

(* [exchange_env] builds the handler from the loop's environment (a handler that needs the clock) *)
let exchange ?max_body ?on_error ?test_mark ?aborted ?shut_first (handler : W.handler) input =
  exchange_env ?max_body ?on_error ?test_mark ?aborted ?shut_first (fun _ -> handler) input

(* [f ()] with fd 2 sent to a pipe: its result and what it wrote to stderr *)
let capture_stderr f =
  flush stderr;
  let r, w = Unix.pipe () in
  let saved = Unix.dup Unix.stderr in
  Unix.dup2 w Unix.stderr;
  Unix.close w;
  let res =
    Fun.protect
      ~finally:(fun () ->
        flush stderr;
        Unix.dup2 saved Unix.stderr;
        Unix.close saved)
      f
  in
  let ic = Unix.in_channel_of_descr r in
  let s = In_channel.input_all ic in
  close_in ic;
  (res, s)

(* the environment with stdin and stdout replaced, for serve_stdio in-process *)
let with_stdio (env : Eio_unix.Stdenv.base) stdin stdout : Eio_unix.Stdenv.base =
  object
    method stdin = stdin
    method stdout = stdout
    method stderr = env#stderr
    method net = env#net
    method domain_mgr = env#domain_mgr
    method process_mgr = env#process_mgr
    method clock = env#clock
    method mono_clock = env#mono_clock
    method fs = env#fs
    method cwd = env#cwd
    method secure_random = env#secure_random
    method debug = env#debug
    method backend_id = env#backend_id
  end

(* one exchange that must be refused: exactly one response, with [status], and no handler call *)
let refused ?max_body status input =
  let calls = ref 0 in
  let out = exchange ?max_body (fun r -> incr calls; W.text 200 ("handled " ^ String.concat "/" r.W.path)) input in
  if not (String.starts_with ~prefix:(Printf.sprintf "HTTP/1.1 %d " status) out) then
    failwith (Printf.sprintf "not a %d for %s:\n%s" status (String.escaped input) out);
  if count out "HTTP/1.1 " <> 1 then failwith ("more than one response for " ^ String.escaped input ^ ":\n" ^ out);
  contains out "connection: close\r\n";
  lacks out "handled";
  Run.eq ~show:string_of_int !calls 0

let echo (r : W.request) =
  W.text 200 (Printf.sprintf "%s|%s|%s" r.W.host (String.concat "/" r.W.path) r.W.body)

let get path = Printf.sprintf "GET %s HTTP/1.1\r\nHost: h\r\n\r\n" path

let init () =
  Run.register "web: path parsing table" (fun () ->
    List.iter
      (fun (t, want) -> Run.eq ~show:(fun p -> t ^ " -> " ^ show_path p) (path_of t) want)
      [ ("/a/b", Some [ "a"; "b" ]);
        ("/a//b/", Some [ "a"; "b" ]);
        ("/", Some []);
        ("/a%2Fb", None);
        ("/a%2fb/c", None);
        ("/..%2F..", None);
        ("/%2F", None);
        ("/a%5Cb", Some [ "a\\b" ]);
        ("/%2e%2e/x", None);
        ("/%2E/x", None);
        ("/../x", None);
        ("/a/./b", None);
        ("/a%00", None);
        ("/a%zz", None);
        ("/a%4", None);
        ("/a%", None);
        (* truncated and non-hex escapes, a mixed-case %2E%2e; an over-long UTF-8 / is its raw
           bytes; %25 decodes once, so %252F is the segment %2F *)
        ("/%2", None);
        ("/%GG", None);
        ("/%2E%2e", None);
        ("/%C0%AF", Some [ "\xc0\xaf" ]);
        ("/%252F", Some [ "%2F" ]);
        ("/a+b", Some [ "a+b" ]);
        ("/caf%C3%A9", Some [ "caf\xc3\xa9" ]);
        ("/x?y=1", Some [ "x" ]);
        ("x", None);
        ("", None);
        ("*", None) ];
    Run.eq ~show:show_path (match parse ~meth:W.Options "*" with Some r -> Some r.W.path | None -> None) (Some []));
  Run.register "web: query parsing" (fun () ->
    let q t = match parse t with Some r -> Some r.W.query | None -> None in
    let show = function Some l -> showp l | None -> "400" in
    Run.eq ~show (q "/?x=1&x=2") (Some [ ("x", "1"); ("x", "2") ]);
    Run.eq ~show (q "/?a=b+c") (Some [ ("a", "b c") ]);
    Run.eq ~show (q "/?a=%2B&&b&c=") (Some [ ("a", "+"); ("b", ""); ("c", "") ]);
    Run.eq ~show (q "/?k%20x=v%3D1") (Some [ ("k x", "v=1") ]);
    Run.eq ~show (q "/?a=%zz") None;
    Run.eq ~show (q "/?a=%00") None;
    (* a decoded / is refused in a path segment only *)
    Run.eq ~show (q "/?p=a%2Fb") (Some [ ("p", "a/b") ]);
    Run.eq ~show (q "/p") (Some []));
  Run.register "web: host normalisation" (fun () ->
    let h headers = match parse ~headers "/" with Some r -> r.W.host | None -> "400" in
    Run.eq ~show:Fun.id (h [ ("Host", "Example.COM:8080") ]) "example.com";
    Run.eq ~show:Fun.id (h [ ("host", "[::1]:80") ]) "::1";
    Run.eq ~show:Fun.id (h [ ("HOST", "[2001:DB8::1]") ]) "2001:db8::1";
    Run.eq ~show:Fun.id (h [ ("Host", "a.b") ]) "a.b";
    Run.eq ~show:Fun.id (h [ ("Host", "a.b:") ]) "a.b";
    (* the trailing dot of a fully-qualified name is dropped (one only) *)
    Run.eq ~show:Fun.id (h [ ("Host", "Example.COM.:8080") ]) "example.com";
    Run.eq ~show:Fun.id (h [ ("Host", "a.b.") ]) "a.b";
    (* no empty DNS label anywhere, and a bracketed literal holds a colon; the trailing-dot
       strip leaves no empty label behind *)
    List.iter
      (fun v -> Run.eq ~show:(fun x -> v ^ " -> " ^ x) (h [ ("Host", v) ]) "400")
      [ "a.b.."; "."; ".."; "..."; "a..b"; ".git"; ".bad"; "a.."; ".a.b"; "a..:80"; "[.]"; "[..]"; "[...]"; "[]"; "[1.2]" ];
    Run.eq ~show:Fun.id (h [ ("Host", "[::1]") ]) "::1";
    Run.eq ~show:Fun.id (h [ ("Host", "[::1]:8080") ]) "::1";
    Run.eq ~show:Fun.id (h [ ("Host", "example.com:") ]) "example.com";
    Run.eq ~show:Fun.id (h [ ("Host", "-x") ]) "-x";
    Run.eq ~show:Fun.id (h [ ("Host", "a.") ]) "a";
    Run.eq ~show:Fun.id (h []) "400";
    Run.eq ~show:Fun.id (h [ ("Host", "a"); ("Host", "b") ]) "400";
    Run.eq ~show:Fun.id (h [ ("Host", "a:x") ]) "400";
    Run.eq ~show:Fun.id (h [ ("Host", "[::1") ]) "400";
    Run.eq ~show:Fun.id (h [ ("Host", "a b") ]) "400";
    Run.eq ~show:Fun.id (h [ ("Host", "a/b") ]) "400";
    Run.eq ~show:Fun.id (h [ ("Host", "") ]) "400";
    (* HTTP/1.0 may omit Host: the empty host, which host? gates to None *)
    (match parse ~http11:false ~headers:[] "/" with
     | Some r -> Run.eq (W.host_of r, W.host_opt r) ("", None)
     | None -> failwith "HTTP/1.0 without Host refused");
    match parse ~headers:[ ("Host", "x.y") ] "/" with Some r -> Run.eq (W.host_opt r) (Some "x.y") | None -> failwith "x.y");
  Run.register "web: headers lower-cased, repeats kept in order" (fun () ->
    match parse ~headers:[ ("Host", "h"); ("X-A", "1"); ("x-a", "2"); ("Content-Type", "t") ] "/" with
    | None -> failwith "refused"
    | Some r ->
        Run.eq ~show:showp r.W.headers [ ("host", "h"); ("x-a", "1"); ("x-a", "2"); ("content-type", "t") ];
        Run.eq (W.header_opt r "X-A") (Some "1");
        Run.eq (W.header_opt r "nope") None);
  Run.register "web: methods and Ui.method" (fun () ->
    Run.eq (List.map W.to_ui_method_opt [ W.Get; W.Head; W.Post; W.Put; W.Patch; W.Delete; W.Options; W.Other "TRACE" ])
      [ Some Nl_rt.Ui.Get; Some Nl_rt.Ui.Head; Some Nl_rt.Ui.Post; Some Nl_rt.Ui.Put; Some Nl_rt.Ui.Patch; Some Nl_rt.Ui.Delete; None; None ]);
  Run.register "web: response constructors" (fun () ->
    let r = W.with_header "X-B" "2" (W.with_header "x-a" "1" (W.json 201 "{}")) in
    Run.eq (W.status_of r, W.mime_of r, W.headers_of r, W.response_body_of r) (201, "application/json", [ ("x-a", "1"); ("X-B", "2") ], "{}");
    Run.eq (W.mime_of (W.text 200 "t")) "text/plain; charset=utf-8";
    Run.eq (W.status_of (W.empty 204), W.mime_of (W.empty 204), W.response_body_of (W.empty 204)) (204, "", "");
    Run.eq (W.status_of W.not_found, W.response_body_of W.not_found) (404, "not found");
    Run.eq (W.status_of (W.bad_request "no"), W.response_body_of (W.bad_request "no")) (400, "no");
    Run.eq (W.mime_of (W.with_header "Content-Type" "text/html" (W.text 200 ""))) "text/html");
  Run.register "web: form" (fun () ->
    let req ?(ct = Some "application/x-www-form-urlencoded") body =
      let headers = ("Host", "h") :: (match ct with Some c -> [ ("Content-Type", c) ] | None -> []) in
      match W.parse_request ~meth:W.Post ~target:"/" ~http11:true ~headers ~body with Some r -> r | None -> failwith "refused"
    in
    let show = function Ok l -> showp l | Error W.Wrong_type -> "Wrong_type" | Error (W.Bad_escape i) -> Printf.sprintf "Bad_escape %d" i in
    Run.eq ~show (W.form (req "a=1&b+c=d%20e&&f")) (Ok [ ("a", "1"); ("b c", "d e"); ("f", "") ]);
    Run.eq ~show (W.form (req ~ct:(Some "Application/X-WWW-Form-Urlencoded; charset=UTF-8") "x=%2B")) (Ok [ ("x", "+") ]);
    Run.eq ~show (W.form (req "")) (Ok []);
    Run.eq ~show (W.form (req ~ct:(Some "application/json") "a=1")) (Error W.Wrong_type);
    Run.eq ~show (W.form (req ~ct:None "a=1")) (Error W.Wrong_type);
    Run.eq ~show (W.form (req "a=1&b=%zz")) (Error (W.Bad_escape 6));
    Run.eq ~show (W.form (req "a%4=1")) (Error (W.Bad_escape 1)));
  Run.register "web: by-host exact, then the default" (fun () ->
    let tag s (_ : W.request) = W.text 200 s in
    let h = W.by_host [ ("Example.com", tag "ex"); ("[::1]", tag "v6"); ("example.com", tag "second") ] (tag "default") in
    let at host = match parse ~headers:[ ("Host", host) ] "/" with Some r -> W.response_body_of (h r) | None -> "400" in
    Run.eq ~show:showl
      (List.map at [ "example.com"; "EXAMPLE.COM:443"; "[::1]:8080"; "www.example.com"; "example.org"; "example.com." ])
      [ "ex"; "ex"; "v6"; "default"; "default"; "ex" ]);
  Run.register "web: serve-flow answers two keep-alive requests in order" (fun () ->
    let out = exchange echo (get "/one" ^ "POST /two HTTP/1.1\r\nHost: H.example:1\r\nContent-Length: 3\r\n\r\nabc") in
    Run.eq ~show:string_of_int (count out "HTTP/1.1 200 OK") 2;
    let i1 = Str.search_forward (Str.regexp_string "h|one|") out 0 and i2 = Str.search_forward (Str.regexp_string "h.example|two|abc") out 0 in
    if i1 >= i2 then failwith ("out of order:\n" ^ out);
    contains out "content-length: 6\r\n";
    lacks out "connection: close");
  Run.register "web: serve-flow chunked body decoded" (fun () ->
    let out = exchange echo "POST /c HTTP/1.1\r\nHost: h\r\nTransfer-Encoding: chunked\r\n\r\n3\r\nabc\r\n2\r\nde\r\n0\r\n\r\n" in
    contains out "HTTP/1.1 200 OK";
    contains out "h|c|abcde");
  Run.register "web: serve-flow over-long head is 431 and closes" (fun () ->
    let calls = ref 0 in
    let line = "GET /" ^ String.make (70 * 1024) 'a' ^ " HTTP/1.1\r\nHost: h\r\n\r\n" in
    let out = exchange (fun r -> incr calls; echo r) (line ^ get "/after") in
    Run.eq ~show:Fun.id out "HTTP/1.1 431 Request Header Fields Too Large\r\ncontent-length: 0\r\nconnection: close\r\n\r\n";
    Run.eq ~show:string_of_int !calls 0;
    (* one header line over the bound too *)
    let out = exchange echo ("GET / HTTP/1.1\r\nHost: h\r\nX-Big: " ^ String.make 66000 'b' ^ "\r\n\r\n") in
    contains out "HTTP/1.1 431");
  Run.register "web: serve-flow body over max-body is 413 and closes" (fun () ->
    let calls = ref 0 in
    let h r = incr calls; echo r in
    let chunked = "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding: chunked\r\n\r\n8\r\n01234567\r\n8\r\n89abcdef\r\n0\r\n\r\n" in
    let out = exchange ~max_body:10 h (chunked ^ get "/after") in
    contains out "HTTP/1.1 413";
    contains out "connection: close";
    Run.eq ~show:string_of_int (count out "HTTP/1.1") 1;
    let out = exchange ~max_body:10 h ("POST / HTTP/1.1\r\nHost: h\r\nContent-Length: 11\r\n\r\n01234567890") in
    contains out "HTTP/1.1 413";
    (* exactly max-body is accepted *)
    let out = exchange ~max_body:10 h ("POST / HTTP/1.1\r\nHost: h\r\nContent-Length: 10\r\n\r\n0123456789") in
    contains out "h||0123456789";
    Run.eq ~show:string_of_int !calls 1);
  Run.register "web: serve-flow refusals are 400 and close" (fun () ->
    let calls = ref 0 in
    let h r = incr calls; echo r in
    List.iter
      (fun input ->
        let out = exchange h (input ^ get "/after") in
        if not (String.starts_with ~prefix:"HTTP/1.1 400 Bad Request\r\n" out) then failwith ("not a 400 for " ^ String.escaped input ^ ":\n" ^ out);
        Run.eq ~show:string_of_int (count out "HTTP/1.1") 1)
      [ "GET / HTTP/1.1\r\n\r\n";  (* missing Host *)
        get "/%2e%2e/x";
        get "/a%00";
        get "/a%zz";
        "POST / HTTP/1.1\r\nHost: h\r\nContent-Length: 2\r\nTransfer-Encoding: chunked\r\n\r\n";
        "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding: gzip\r\n\r\n";
        "POST / HTTP/1.1\r\nHost: h\r\nContent-Length: 2\r\nContent-Length: 2\r\n\r\nab";
        "POST / HTTP/1.1\r\nHost: h\r\nContent-Length: -1\r\n\r\n" ];
    Run.eq ~show:string_of_int !calls 0;
    (* a body shorter than its Content-Length (the client closed early) *)
    let out = exchange h "POST / HTTP/1.1\r\nHost: h\r\nContent-Length: 9\r\n\r\nabc" in
    contains out "HTTP/1.1 400";
    Run.eq ~show:string_of_int !calls 0);
  Run.register "web: serve-flow handler exception is 500, empty, one on_error line" (fun () ->
    let seen = ref [] in
    let boom (r : W.request) = if r.W.path = [ "boom" ] then failwith ("secret " ^ r.W.body) else echo r in
    let out = exchange ~on_error:(fun s -> seen := s :: !seen) boom (get "/boom" ^ get "/fine") in
    Run.eq ~show:showl !seen [ "Failure" ];
    contains out "HTTP/1.1 500 Internal Server Error\r\n";
    contains out "content-length: 0\r\n";
    lacks out "secret";
    (* keep-alive survives a 500: the next request is answered *)
    contains out "h|fine|";
    let out = exchange ~on_error:(fun s -> seen := s :: !seen) (fun _ -> raise Not_found) (get "/") in
    contains out "HTTP/1.1 500";
    Run.eq ~show:showl !seen [ "Not_found"; "Failure" ]);
  Run.register "web: serve-flow HEAD keeps Content-Length, sends no body; Connection: close honoured" (fun () ->
    let out = exchange echo ("HEAD /x HTTP/1.1\r\nHost: h\r\n\r\n" ^ "GET /y HTTP/1.1\r\nHost: h\r\nConnection: close\r\n\r\n" ^ get "/z") in
    contains out "content-length: 4\r\n\r\nHTTP/1.1 200";
    contains out "h|y|";
    contains out "connection: close";
    lacks out "h|x|";
    lacks out "h|z|");
  Run.register "web: serve-stdio over a pipe pair" (fun () ->
    Eio_main.run @@ fun env ->
    Eio.Switch.run @@ fun sw ->
    let in_src, in_sink = Eio_unix.pipe sw and out_src, out_sink = Eio_unix.pipe sw in
    let env = with_stdio (env :> Eio_unix.Stdenv.base) in_src out_sink in
    let out = ref "" in
    Eio.Fiber.both
      (fun () ->
        W.serve_stdio env echo;
        Eio.Resource.close out_sink)
      (fun () ->
        Eio.Flow.copy_string (get "/s1" ^ "POST /s2 HTTP/1.1\r\nHost: h\r\nContent-Length: 2\r\n\r\nok") in_sink;
        Eio.Resource.close in_sink;
        out := Eio.Buf_read.(parse_exn take_all) ~max_size:1_000_000 out_src);
    Run.eq ~show:string_of_int (count !out "HTTP/1.1 200 OK") 2;
    contains !out "h|s1|";
    contains !out "h|s2|ok");
  (* raw inputs: each is one response and a close, never a smuggled second request *)
  Run.register "web: a GET framing a chunked body is refused, not desynced" (fun () ->
    refused 400 "GET /a HTTP/1.1\r\nHost: h\r\nTransfer-Encoding: chunked\r\n\r\n20\r\nGET /admin HTTP/1.1\r\nHost: h\r\n\r\n\r\n0\r\n\r\n";
    refused 400 "HEAD /a HTTP/1.1\r\nHost: h\r\nTransfer-Encoding: chunked\r\n\r\n0\r\n\r\n";
    refused 400 "DELETE /a HTTP/1.1\r\nHost: h\r\nContent-Length: 3\r\n\r\nabc";
    refused 400 "OPTIONS * HTTP/1.1\r\nHost: h\r\nContent-Length: 1\r\n\r\nx";
    (* Content-Length: 0 on a GET is no body *)
    let out = exchange echo "GET /z HTTP/1.1\r\nHost: h\r\nContent-Length: 0\r\n\r\n" in
    contains out "h|z|");
  Run.register "web: a 16-digit chunk size decodes; the smuggled GET stays body" (fun () ->
    let calls = ref [] in
    let h (r : W.request) = calls := String.concat "/" r.W.path :: !calls; echo r in
    let smuggled = "GET /admin HTTP/1.1\r\nHost: h\r\n\r\n" in
    Run.eq ~show:string_of_int (String.length smuggled) 0x20;
    let out = exchange h ("POST /a HTTP/1.1\r\nHost: h\r\nTransfer-Encoding: chunked\r\n\r\n0000000000000020\r\n" ^ smuggled ^ "\r\n0\r\n\r\n") in
    Run.eq ~show:showl !calls [ "a" ];
    Run.eq ~show:string_of_int (count out "HTTP/1.1 200 OK") 1;
    contains out ("h|a|" ^ smuggled);
    (* 17 digits, a non-hex size, an empty size *)
    List.iter
      (fun size -> refused 400 ("POST /a HTTP/1.1\r\nHost: h\r\nTransfer-Encoding: chunked\r\n\r\n" ^ size ^ "\r\n" ^ smuggled ^ "\r\n0\r\n\r\n"))
      [ "00000000000000020"; "zz"; ""; " 20"; "+20" ];
    (* an extension is ignored *)
    let out = exchange echo "POST /e HTTP/1.1\r\nHost: h\r\nTransfer-Encoding: chunked\r\n\r\n3;name=v\r\nabc\r\n0\r\n\r\n" in
    contains out "h|e|abc");
  Run.register "web: bare-LF chunk lines and chunk overruns are 400" (fun () ->
    let post body = "POST /a HTTP/1.1\r\nHost: h\r\nTransfer-Encoding: chunked\r\n\r\n" ^ body ^ get "/after" in
    refused 400 (post "5\nhello\r\n0\r\n\r\n");
    refused 400 (post "5\r\nhello\n0\r\n\r\n");
    refused 400 (post "5\r\nhelloXXX\r\n0\r\n\r\n");
    refused 400 (post "5\r\nhello\r\n0\r\n\n");
    refused 400 (post "5\r\nhel");
    refused 400 "POST /a HTTP/1.1\r\nHost: h\r\nTransfer-Encoding: chunked\r\n\r\n5\r\nhel");
  Run.register "web: Wire EOF pieces raise Truncated; serve-flow answers each 400 and closes" (fun () ->
    let module Wi = W.Wire in
    let chunked = "POST /a HTTP/1.1\r\nHost: h\r\nTransfer-Encoding: chunked\r\n\r\n" in
    (* EOF after a chunk's data, inside a size line, inside the trailers, inside a header line, inside a fixed body *)
    let cut = [ "5\r\nhello"; "5\r\nhello\r"; "5\r\nhello\r\n0"; "5\r\nhello\r\n0\r\n"; "5\r\nhello\r\n0\r\nX-T: t\r\n" ] in
    List.iter (fun body -> refused 400 (chunked ^ body)) cut;
    refused 400 "POST /a HTTP/1.1\r\nHost: h\r\nX-A: b";
    (* EOF inside the request line *)
    refused 400 "GET / HT";
    refused 400 "GET / HTTP/1.1\r";
    (* a body cut short on a keep-alive connection after a good first request: the first is answered, the second is
       400 and closes, and the handler runs once *)
    let calls = ref 0 in
    let out =
      exchange (fun r -> incr calls; echo r) (get "/a" ^ "POST /b HTTP/1.1\r\nHost: h\r\nContent-Length: 5\r\n\r\nab")
    in
    Run.eq ~show:string_of_int (count out "HTTP/1.1 ") 2;
    contains out "h|a|";
    let second = List.nth (Str.split (Str.regexp_string "HTTP/1.1 ") out) 1 in
    if not (String.starts_with ~prefix:"400 " second) then failwith ("the second response is not a 400:\n" ^ out);
    contains second "connection: close\r\n";
    Run.eq ~show:string_of_int !calls 1;
    let outcome f s =
      match f (Eio.Buf_read.of_string s) with
      | () -> "ok"
      | exception Wi.Truncated -> "truncated"
      | exception Wi.Refuse n -> "refuse " ^ string_of_int n
    in
    let chunk s = outcome (fun ic -> Wi.read_chunked ~max_body:100 ic (Buffer.create 8)) s in
    List.iter (fun s -> Run.eq ~show:Fun.id (chunk s) "truncated") ("5\r\nhel" :: cut);
    Run.eq ~show:Fun.id (chunk "5\r\nhelloXX") "refuse 400";
    Run.eq ~show:Fun.id (chunk "5\r\nhello\r\n0\r\n\r\n") "ok";
    Run.eq ~show:Fun.id (outcome (fun ic -> Wi.take_exact ic 4 (Buffer.create 4)) "abc") "truncated";
    Run.eq ~show:Fun.id (outcome (fun ic -> ignore (Wi.crlf_line ic)) "abc") "truncated";
    Run.eq ~show:Fun.id (outcome (fun ic -> ignore (Wi.crlf_line ic)) "abc\n") "refuse 400";
    Run.eq ~show:Fun.id (outcome (fun ic -> ignore (Wi.head_fields ~used:(ref 0) ic)) "X: a\r\n") "truncated";
    Run.eq ~show:Fun.id (outcome (fun ic -> ignore (Wi.head_fields ~max_fields:1 ~used:(ref 0) ic)) "X: a\r\nY: b\r\n\r\n") "refuse 431";
    Run.eq ~show:showp (Wi.head_fields ~used:(ref 0) (Eio.Buf_read.of_string "X:  a \r\nY:b\r\n\r\n")) [ ("X", "a"); ("Y", "b") ];
    Run.eq ~show:Fun.id (outcome (fun ic -> ignore (Wi.head_line ~used:(ref (Wi.header_bound - 2)) ic)) "ab\r\n") "refuse 431");
  Run.register "web: Transfer-Encoding is compared case-insensitively; anything but one chunked is 400" (fun () ->
    let out = exchange echo ("POST /c HTTP/1.1\r\nHost: h\r\nTransfer-Encoding: Chunked\r\n\r\n3\r\nabc\r\n0\r\n\r\n" ^ get "/after") in
    contains out "h|c|abc";
    contains out "h|after|";
    List.iter
      (fun te -> refused 400 ("POST /a HTTP/1.1\r\nHost: h\r\nTransfer-Encoding: " ^ te ^ "\r\n\r\n0\r\n\r\n"))
      [ "gzip, chunked"; "chunked, chunked"; "identity"; "" ];
    refused 400 "POST /a HTTP/1.1\r\nHost: h\r\nTransfer-Encoding: chunked\r\nTransfer-Encoding: chunked\r\n\r\n0\r\n\r\n");
  Run.register "web: head bytes validated (bare LF, CR, NUL, non-token method)" (fun () ->
    refused 400 "POST / HTTP/1.1\r\nHost: h\r\nX: a\nTransfer-Encoding: chunked\r\n\r\n20\r\nGET /admin HTTP/1.1\r\nHost: h\r\n\r\n\r\n0\r\n\r\n";
    refused 400 "GET /a\rb HTTP/1.1\r\nHost: h\r\n\r\n";
    refused 400 "GET /a\000b HTTP/1.1\r\nHost: h\r\n\r\n";
    refused 400 "GET /a\tb HTTP/1.1\r\nHost: h\r\n\r\n";
    refused 400 "GE\000T / HTTP/1.1\r\nHost: h\r\n\r\n";
    refused 400 "G(T / HTTP/1.1\r\nHost: h\r\n\r\n";
    refused 400 "GET / HTTP/1.1\nHost: h\r\n\r\n";
    refused 400 "GET  / HTTP/1.1\r\nHost: h\r\n\r\n";
    refused 400 "GET / HTTP/2.0\r\nHost: h\r\n\r\n";
    refused 400 "GET / HTTP/1.1\r\nHost: h\r\nX: a\001b\r\n\r\n";
    refused 400 "GET / HTTP/1.1\r\nHost: h\r\nX : a\r\n\r\n";
    refused 400 "GET / HTTP/1.1\r\nHost: h\r\nX: a\r\n folded\r\n\r\n";
    refused 400 "GET / HTTP/1.1\r\nHost: h\r\nX: a\rb\r\n\r\n";
    refused 400 "GET http://h/ HTTP/1.1\r\nHost: h\r\n\r\n";
    (* a head cut short by the client *)
    refused 400 "GET / HTTP/1.1\r\nHost: h\r\n";
    (* blank lines before the request line are skipped; a tab inside a value is kept *)
    let out = exchange (fun r -> W.text 200 (Option.value ~default:"-" (W.header_opt r "x"))) "\r\n\r\nGET / HTTP/1.1\r\nHost: h\r\nX:  a\tb \r\n\r\n" in
    contains out "\r\n\r\na\tb");
  Run.register "web: Content-Length framing: exact, short, malformed" (fun () ->
    refused 400 "POST / HTTP/1.1\r\nHost: h\r\nContent-Length: 2\r\nTransfer-Encoding: chunked\r\n\r\nab";
    refused 400 "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding: chunked\r\nContent-Length: 2\r\n\r\nab";
    refused 400 "POST / HTTP/1.1\r\nHost: h\r\nContent-Length: 9\r\n\r\nabc";
    refused 400 "POST / HTTP/1.1\r\nHost: h\r\nContent-Length: +3\r\n\r\nabc";
    refused 400 "POST / HTTP/1.1\r\nHost: h\r\nContent-Length: 3, 3\r\n\r\nabc";
    refused 400 "POST / HTTP/1.1\r\nHost: h\r\nContent-Length: \r\n\r\n";
    refused 413 "POST / HTTP/1.1\r\nHost: h\r\nContent-Length: 99999999999999999999999\r\n\r\n";
    (* the body ends exactly at its length: the rest is the next request *)
    let out = exchange echo ("POST /p HTTP/1.1\r\nHost: h\r\nContent-Length: 0003\r\n\r\nabc" ^ get "/q") in
    contains out "h|p|abc";
    contains out "h|q|");
  Run.register "web: pipelined requests in one write, keep-alive after a chunked body" (fun () ->
    let out =
      exchange echo
        (get "/one"
        ^ "POST /two HTTP/1.1\r\nHost: h\r\nTransfer-Encoding: chunked\r\n\r\n2\r\nab\r\n1\r\nc\r\n0\r\nX-Trailer: t\r\n\r\n"
        ^ "POST /three HTTP/1.1\r\nHost: h\r\nContent-Length: 2\r\n\r\nxy"
        ^ get "/four")
    in
    Run.eq ~show:string_of_int (count out "HTTP/1.1 200 OK") 4;
    let at s = Str.search_forward (Str.regexp_string s) out 0 in
    if not (at "h|one|" < at "h|two|abc" && at "h|two|abc" < at "h|three|xy" && at "h|three|xy" < at "h|four|") then failwith ("order:\n" ^ out);
    lacks out "connection: close";
    lacks out "X-Trailer");
  Run.register "web: chunk limits: per chunk and cumulative over max-body are 413; trailers bounded" (fun () ->
    let post body = "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding: chunked\r\n\r\n" ^ body in
    refused ~max_body:10 413 (post "b\r\n0123456789a\r\n0\r\n\r\n");
    refused ~max_body:10 413 (post "6\r\n012345\r\n5\r\n6789a\r\n0\r\n\r\n");
    refused ~max_body:10 413 (post "ffffffffffffffff\r\n");
    let out = exchange ~max_body:10 echo (post "6\r\n012345\r\n4\r\n6789\r\n0\r\n\r\n") in
    contains out "h||0123456789";
    let many = String.concat "" (List.init 3000 (fun i -> Printf.sprintf "X-T%d: %s\r\n" i (String.make 20 't'))) in
    refused 400 (post ("0\r\n" ^ many ^ "\r\n")));
  Run.register "web: a 70 KiB body under a small head is answered (max-body reachable)" (fun () ->
    let big = String.make (70 * 1024) 'q' in
    let out = exchange (fun r -> W.text 200 (string_of_int (String.length r.W.body))) (Printf.sprintf "POST / HTTP/1.1\r\nHost: h\r\nContent-Length: %d\r\n\r\n%s" (String.length big) big) in
    contains out "\r\n\r\n71680";
    let out =
      exchange (fun r -> W.text 200 (string_of_int (String.length r.W.body)))
        (Printf.sprintf "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding: chunked\r\n\r\n%x\r\n%s\r\n0\r\n\r\n" (String.length big) big)
    in
    contains out "\r\n\r\n71680");
  Run.register "web: HTTP/1.0 without Host is answered and closed; 204 has no content-length" (fun () ->
    let out = exchange echo ("GET /old HTTP/1.0\r\n\r\n" ^ get "/after") in
    contains out "HTTP/1.1 200 OK";
    contains out "|old|";
    contains out "connection: close";
    lacks out "after";
    let out = exchange (fun _ -> W.with_header "X-A" "1" (W.empty 204)) (get "/") in
    Run.eq ~show:Fun.id out "HTTP/1.1 204 No Content\r\nX-A: 1\r\n\r\n";
    let out = exchange (fun _ -> W.text 299 "odd") (get "/") in
    contains out "HTTP/1.1 299 \r\n");
  Run.register "web: abort in a handler is 500 and close, stderr line, on_error Aborted" (fun () ->
    let seen = ref [] in
    let h (r : W.request) = if r.W.path = [ "die" ] then Nl_rt.abort "nl: runtime check failed: web-test" else echo r in
    let out, err = capture_stderr (fun () -> exchange ~test_mark:(fun () -> false) ~on_error:(fun s -> seen := s :: !seen) h (get "/die" ^ get "/after")) in
    Run.eq ~show:showl !seen [ "Aborted" ];
    contains out "HTTP/1.1 500 Internal Server Error\r\ncontent-length: 0\r\nconnection: close\r\n\r\n";
    Run.eq ~show:string_of_int (count out "HTTP/1.1 ") 1;
    contains err "nl: runtime check failed: web-test";
    (* a 1xx is never a final answer: the constructor aborts, contained the same way *)
    let seen = ref [] in
    let out, _ = capture_stderr (fun () -> exchange ~test_mark:(fun () -> false) ~on_error:(fun s -> seen := s :: !seen) (fun _ -> W.empty 101) (get "/")) in
    contains out "HTTP/1.1 500";
    Run.eq ~show:showl !seen [ "Aborted" ];
    (* outside a handler the abort is not contained: the hook is false *)
    Run.eq (!Nl_rt.serving ()) false;
    Eio_main.run (fun _ -> Run.eq (!Nl_rt.serving ()) false));
  Run.register "web: abort under the test mark is re-raised after the reply" (fun () ->
    let aborted = ref None in
    let out, err =
      capture_stderr (fun () -> exchange ~test_mark:(fun () -> true) ~aborted ~on_error:(fun _ -> ()) (fun _ -> Nl_rt.abort "nl: boom in test") (get "/"))
    in
    Run.eq !aborted (Some "nl: boom in test");
    contains out "HTTP/1.1 500";
    contains err "nl: boom in test");
  (* Nl_rt_web.with_request_boundary is the serving mark for an OCaml host: an abort under it raises
     Aborted. Each test first checks the test mark is off, so a raise proves the boundary; a failure of
     the boundary exits the suite with 2 *)
  let aborted_with f = match f () with _ -> None | exception Nl_rt.Aborted m -> Some m in
  Run.register "web: boundary: an abort inside raises Aborted; the mark is off before and after" (fun () ->
    Run.eq (Nl_rt.under_test ()) false;
    Eio_main.run (fun _ ->
      Run.eq (!Nl_rt.serving ()) false;
      Run.eq (aborted_with (fun () -> W.with_request_boundary (fun () -> Nl_rt.abort "nl: b1"))) (Some "nl: b1");
      Run.eq (W.with_request_boundary (fun () -> !Nl_rt.serving ())) true;
      Run.eq (!Nl_rt.serving ()) false;
      Run.eq (aborted_with (fun () -> W.with_request_boundary (fun () -> Nl_rt.div 1 0))) (Some "nl: division by zero");
      Run.eq (!Nl_rt.serving ()) false));
  Run.register "web: boundary: forked fibers inherit it" (fun () ->
    Run.eq (Nl_rt.under_test ()) false;
    Eio_main.run (fun _ ->
      let got =
        aborted_with (fun () ->
          W.with_request_boundary (fun () ->
            Eio.Switch.run (fun sw -> Eio.Fiber.fork ~sw (fun () -> Eio.Fiber.yield (); ignore (Nl_rt.abort "nl: b2" : unit)))))
      in
      Run.eq got (Some "nl: b2")));
  Run.register "web: boundary: values and other exceptions pass through; it nests" (fun () ->
    Run.eq (Nl_rt.under_test ()) false;
    Eio_main.run (fun _ ->
      Run.eq ~show:string_of_int (W.with_request_boundary (fun () -> 42)) 42;
      Run.eq (match W.with_request_boundary (fun () -> raise Exit) with () -> "none" | exception Exit -> "Exit") "Exit";
      Run.eq
        (W.with_request_boundary (fun () ->
           let inner = W.with_request_boundary (fun () -> !Nl_rt.serving ()) in
           (inner, !Nl_rt.serving ())))
        (true, true);
      Run.eq (!Nl_rt.serving ()) false));
  Run.register "web: boundary: outside Eio it is Invalid_argument and f does not run" (fun () ->
    Run.eq (Nl_rt.under_test ()) false;
    let ran = ref false in
    let r = match W.with_request_boundary (fun () -> ran := true) with () -> None | exception Invalid_argument m -> Some m in
    Run.eq r (Some "Nl_rt_web.with_request_boundary: not inside an Eio fiber");
    Run.eq !ran false);
  Run.register "web: boundary: an abort unwinding a guard poisons it" (fun () ->
    Run.eq (Nl_rt.under_test ()) false;
    Eio_main.run (fun _ ->
      let g = Nl_rt.Guard.create (fun () -> ref 0) in
      Run.eq (aborted_with (fun () -> W.with_request_boundary (fun () -> Nl_rt.Guard.with_lock g (fun c -> c := 1; Nl_rt.abort "nl: g")))) (Some "nl: g");
      let ran = ref false in
      Run.eq (aborted_with (fun () -> W.with_request_boundary (fun () -> Nl_rt.Guard.with_lock g (fun _ -> ran := true)))) (Some Nl_rt.Guard.poisoned_message);
      Run.eq !ran false;
      let h = Nl_rt.Guard.create (fun () -> 7) in
      Run.eq ~show:string_of_int (W.with_request_boundary (fun () -> Nl_rt.Guard.with_lock h (fun v -> v))) 7));
  Run.register "web: boundary: Domain_manager.run is outside it" (fun () ->
    Run.eq (Nl_rt.under_test ()) false;
    Eio_main.run (fun env ->
      let other = W.with_request_boundary (fun () -> Eio.Domain_manager.run (Eio.Stdenv.domain_mgr env) (fun () -> !Nl_rt.serving ())) in
      Run.eq other false));
  Run.register "web: lingering close: the client reads the 413 with its body unread" (fun () ->
    let body = String.make (100 * 1024) 'u' in
    let out = exchange ~shut_first:false echo ("POST / HTTP/1.1\r\nHost: h\r\nContent-Length: 2000000\r\n\r\n" ^ body) in
    if not (String.starts_with ~prefix:"HTTP/1.1 413 Content Too Large\r\n" out) then failwith out;
    contains out "connection: close";
    (* a 431 likewise, with the oversized head still arriving *)
    let out = exchange ~shut_first:false echo ("GET /" ^ String.make (100 * 1024) 'a' ^ " HTTP/1.1\r\nHost: h\r\n\r\n") in
    if not (String.starts_with ~prefix:"HTTP/1.1 431" out) then failwith out);
  Run.register "web: host? checks its byte set itself" (fun () ->
    let req host = match parse ~headers:[ ("Host", host) ] "/" with Some r -> r | None -> failwith host in
    Run.eq (W.host_opt (req "Example.com:80")) (Some "example.com");
    Run.eq (W.host_opt (req "[::1]")) (Some "::1");
    (* a record the parser would never build (request is private; forged here through its representation) *)
    let forged host : W.request = Obj.magic (W.Get, "/", host, ([] : string list), ([] : (string * string) list), ([] : (string * string) list), "", false) in
    Run.eq (W.host_opt (forged "ok.host")) (Some "ok.host");
    Run.eq (W.host_opt (forged "a b")) None;
    Run.eq (W.host_opt (forged "x\r\ny")) None;
    Run.eq (W.host_opt (forged "Upper")) None;
    Run.eq (W.host_opt (forged "h:80")) None;
    Run.eq (W.host_opt (forged "")) None;
    (* the same label and colon rules as the parser's *)
    List.iter (fun v -> Run.eq ~show:(fun o -> v ^ " -> " ^ Option.value o ~default:"None") (W.host_opt (forged v)) None)
      [ "."; ".."; "..."; "a..b"; ".git"; "a."; "a.."; "1.2.3."; "a b" ];
    Run.eq (W.host_opt (forged "::1")) (Some "::1");
    Run.eq (W.host_opt (forged "1.2.3.4")) (Some "1.2.3.4");
    Run.eq (W.host_opt (forged "-x")) (Some "-x"));
  (* built inside a handler, where the abort is contained (outside one it would exit the test runner) *)
  Run.register "web: by-host aborts on a table host that is not a host" (fun () ->
    let seen = ref [] in
    let h r = W.by_host [ ("example.com/", fun _ -> W.not_found) ] (fun _ -> W.text 200 "default") r in
    let out, err = capture_stderr (fun () -> exchange ~test_mark:(fun () -> false) ~on_error:(fun s -> seen := s :: !seen) h (get "/")) in
    contains out "HTTP/1.1 500";
    Run.eq ~show:showl !seen [ "Aborted" ];
    contains err "Web.by-host: \"example.com/\" is not a host");
  (* response is private and the writer re-checks it; forged here through its
     representation, as the request is above *)
  Run.register "web: a forged response is never written: 500, close, on_error Bad-response" (fun () ->
    let forged status headers : W.response = Obj.magic (status, "", (headers : (string * string) list), "x") in
    List.iter
      (fun bad ->
        let seen = ref [] in
        let out = exchange ~on_error:(fun s -> seen := s :: !seen) (fun _ -> bad) (get "/a" ^ get "/b") in
        Run.eq ~show:Fun.id out "HTTP/1.1 500 Internal Server Error\r\ncontent-length: 0\r\nconnection: close\r\n\r\n";
        Run.eq ~show:showl !seen [ "Bad-response" ])
      [ forged 200 [ ("X", "a\r\nContent-Length: 0\r\n\r\nHTTP/1.1 200 OK") ]; forged 101 []; forged 600 []; forged 200 [ ("X Y", "1") ];
        forged 200 [ ("X", "a\000b") ];
        (* server-owned names, any case *)
        forged 200 [ ("Content-Length", "0") ]; forged 200 [ ("transfer-encoding", "chunked") ];
        forged 200 [ ("CONNECTION", "keep-alive") ]; forged 200 [ ("Content-Type", "text/plain") ]; (Obj.magic (200, "text/html\r\nX: 1", ([] : (string * string) list), "") : W.response) ];
    (* a well-formed response through the constructors is untouched *)
    let out = exchange (fun _ -> W.with_header "X-A" "1" (W.text 200 "ok")) (get "/a") in
    contains out "X-A: 1\r\n";
    contains out "\r\n\r\nok");
  (* the cumulative head bound, reached by many small header lines (no single line is long) *)
  Run.register "web: 431 by many small header lines summing past 64 KiB, connection closed" (fun () ->
    let calls = ref 0 in
    let lines = String.concat "" (List.init 3000 (fun i -> Printf.sprintf "X-H%d: %s\r\n" i (String.make 20 'v'))) in
    let out = exchange ~shut_first:false (fun r -> incr calls; echo r) ("GET / HTTP/1.1\r\nHost: h\r\n" ^ lines ^ "\r\n" ^ get "/after") in
    Run.eq ~show:Fun.id out "HTTP/1.1 431 Request Header Fields Too Large\r\ncontent-length: 0\r\nconnection: close\r\n\r\n";
    Run.eq ~show:string_of_int !calls 0;
    (* a blank-line flood before the request line goes through the same counter *)
    let out = exchange ~shut_first:false echo (String.concat "" (List.init 33000 (fun _ -> "\r\n")) ^ get "/x") in
    Run.eq ~show:Fun.id out "HTTP/1.1 431 Request Header Fields Too Large\r\ncontent-length: 0\r\nconnection: close\r\n\r\n");
  (* a chunk line (size and extensions) over 1 KiB is a 400 *)
  Run.register "web: a chunk extension over 1 KiB is 400" (fun () ->
    let out = exchange echo ("POST /c HTTP/1.1\r\nHost: h\r\nTransfer-Encoding: chunked\r\n\r\n1;" ^ String.make 1100 'e' ^ "\r\nx\r\n0\r\n\r\n") in
    if not (String.starts_with ~prefix:"HTTP/1.1 400" out) then failwith out;
    let out = exchange echo ("POST /c HTTP/1.1\r\nHost: h\r\nTransfer-Encoding: chunked\r\n\r\n1;" ^ String.make 900 'e' ^ "\r\nx\r\n0\r\n\r\n") in
    contains out "HTTP/1.1 200");
  (* an abort inside Mutex.with-lock poisons the guard, so the half-written state is never served *)
  Run.register "web: an abort under a guard poisons it; the next lock is a contained abort" (fun () ->
    let store = Nl_rt.Guard.create (fun () -> Hashtbl.create 4) in
    let h (r : W.request) =
      Nl_rt.Guard.with_lock store (fun t ->
          match r.W.path with
          | [ "half" ] ->
              Hashtbl.replace t "a" 1;
              (* the second of two dependent writes never happens *)
              ignore (Nl_rt.div 1 0);
              Hashtbl.replace t "b" 1;
              W.text 200 "both"
          | _ -> W.text 200 (string_of_int (Hashtbl.length t)))
    in
    let seen = ref [] in
    let out, err = capture_stderr (fun () -> exchange ~test_mark:(fun () -> false) ~on_error:(fun s -> seen := s :: !seen) h (get "/half")) in
    contains out "HTTP/1.1 500 Internal Server Error";
    contains err "nl: division by zero";
    let out, err = capture_stderr (fun () -> exchange ~test_mark:(fun () -> false) ~on_error:(fun s -> seen := s :: !seen) h (get "/read")) in
    contains out "HTTP/1.1 500 Internal Server Error\r\ncontent-length: 0\r\nconnection: close\r\n\r\n";
    lacks out "200";
    contains err "nl: Mutex: guard poisoned by an earlier abort";
    Run.eq ~show:showl !seen [ "Aborted"; "Aborted" ];
    (* only an abort poisons: an exception through a guard leaves it usable, and a fresh guard is not poisoned *)
    let g = Nl_rt.Guard.create (fun () -> 1) in
    Run.eq (try Nl_rt.Guard.with_lock g (fun _ -> raise Exit) with Exit -> 0) 0;
    Run.eq (Nl_rt.Guard.with_lock g (fun x -> x)) 1;
    (* swap-lock poisons the same way *)
    let saved = !Nl_rt.serving in
    Nl_rt.serving := (fun () -> true);
    Fun.protect ~finally:(fun () -> Nl_rt.serving := saved) (fun () ->
        Run.eq (try Nl_rt.Guard.swap_lock g (fun _ -> Nl_rt.abort "nl: x") with Nl_rt.Aborted m -> m) "nl: x";
        Run.eq (try Nl_rt.Guard.with_lock g (fun x -> string_of_int x) with Nl_rt.Aborted m -> m) Nl_rt.Guard.poisoned_message));
  (* the depth scan covers every way Yojson nests, and comments cannot hide an opener *)
  Run.register "web: JSON depth scan counts ( and <, refuses / outside a string and a closer below 0" (fun () ->
    let none what s = if Nl_rt.Req_json.json_opt s <> None then failwith (what ^ " parsed") in
    let rep k s = String.concat "" (List.init k (fun _ -> s)) in
    none "(x513" (rep 513 "(");
    none "<\"a\":x513" (rep 513 "<\"a\":");
    none "[/*\"*/ + [x513" ("[/*\"*/" ^ rep 513 "[");
    if Nl_rt.Req_json.depth_ok (rep 513 "(") || Nl_rt.Req_json.depth_ok (rep 513 "<\"a\":") then failwith "scan missed ( or <";
    if Nl_rt.Req_json.depth_ok ("[/*\"*/" ^ rep 513 "[") then failwith "scan missed the comment";
    (* [ and { mixed: 512 levels parse, 513 are refused *)
    let mixed k = String.concat "" (List.init k (fun i -> if i mod 2 = 0 then "[" else "{\"a\":")) ^ "1" ^ String.concat "" (List.init k (fun i -> if (k - 1 - i) mod 2 = 0 then "]" else "}")) in
    if Nl_rt.Req_json.json_opt (mixed 512) = None then failwith "mixed 512 refused";
    none "mixed 513" (mixed 513);
    (* a / inside a string is not a comment *)
    (match Nl_rt.Req_json.json_opt {|{"p":"a/b","q":"/*x*/ //y"}|} with
     | Some (`Assoc [ ("p", `String "a/b"); ("q", `String "/*x*/ //y") ]) -> ()
     | _ -> failwith "slash in a string refused");
    (* a closer with no opener: depth below 0 *)
    none "]" "]";
    if Nl_rt.Req_json.depth_ok "]" || Nl_rt.Req_json.depth_ok "1}" then failwith "depth below 0 passed");
  (* a Stack_overflow or Out_of_memory through a lock poisons it too (hooks of nl_rt.web) *)
  Run.register "web: Stack_overflow inside with_lock poisons the guard" (fun () ->
    let g = Nl_rt.Guard.create (fun () -> 1) in
    Run.eq (try Nl_rt.Guard.with_lock g (fun _ -> raise Stack_overflow) with Stack_overflow -> 0) 0;
    let saved = !Nl_rt.serving in
    Nl_rt.serving := (fun () -> true);
    Fun.protect ~finally:(fun () -> Nl_rt.serving := saved) (fun () ->
        Run.eq (try Nl_rt.Guard.with_lock g (fun x -> string_of_int x) with Nl_rt.Aborted m -> m) Nl_rt.Guard.poisoned_message);
    let g2 = Nl_rt.Guard.create (fun () -> 2) in
    Run.eq (try Nl_rt.Guard.swap_lock g2 (fun _ -> raise Out_of_memory) with Out_of_memory -> 0) 0;
    Fun.protect ~finally:(fun () -> Nl_rt.serving := saved) (fun () ->
        Nl_rt.serving := (fun () -> true);
        Run.eq (try Nl_rt.Guard.with_lock g2 (fun x -> string_of_int x) with Nl_rt.Aborted m -> m) Nl_rt.Guard.poisoned_message);
    (* still only these: Exit leaves a fresh guard usable *)
    let g3 = Nl_rt.Guard.create (fun () -> 3) in
    Run.eq (try Nl_rt.Guard.with_lock g3 (fun _ -> raise Exit) with Exit -> 0) 0;
    Run.eq (Nl_rt.Guard.with_lock g3 (fun x -> x)) 3);
  (* nesting is bounded before Yojson recurses *)
  Run.register "web: JSON nested past 512 levels is refused before parsing; a 1 MB [ body is 400" (fun () ->
    let nest k = String.make k '[' ^ String.make k ']' in
    if Nl_rt.Req_json.json_opt (nest 512) = None then failwith "512 levels refused";
    if Nl_rt.Req_json.json_opt (nest 513) <> None then failwith "513 levels parsed";
    let obj k = String.concat "" (List.init k (fun _ -> "{\"a\":")) ^ "1" ^ String.make k '}' in
    if Nl_rt.Req_json.json_opt (obj 512) = None then failwith "512 objects refused";
    if Nl_rt.Req_json.json_opt (obj 513) <> None then failwith "513 objects parsed";
    (* brackets inside a string literal, escaped quotes included, are not nesting *)
    let s = "[\"" ^ String.make 600 '[' ^ "\\\"" ^ String.make 600 '{' ^ "\"]" in
    if Nl_rt.Req_json.json_opt s = None then failwith "brackets in a string counted";
    (* siblings do not add up: depth, not count *)
    if Nl_rt.Req_json.json_opt ("[" ^ String.concat "," (List.init 2000 (fun _ -> "[]")) ^ "]") = None then failwith "siblings counted";
    let params = Nl_rt.Route_core.make [ Nl_rt.Route_core.json_field "b" "b" ] (fun _ -> []) (fun _ -> Ok ()) in
    let route = Nl_rt.Route.make Nl_rt.Ui.Post "/p" params Nl_rt.Json_write.int (fun _ -> Ok 0) in
    let calls = ref 0 in
    let h = match W.dispatch [ W.arm route (fun _ () -> incr calls; 1) ] with Ok h -> h | Error _ -> failwith "conflict" in
    let body = String.make 1_000_000 '[' in
    let out =
      exchange h
        (Printf.sprintf "POST /p HTTP/1.1\r\nHost: h\r\nContent-Type: application/json\r\nContent-Length: %d\r\n\r\n%s" (String.length body) body)
    in
    if not (String.starts_with ~prefix:"HTTP/1.1 400 " out) then failwith (String.sub out 0 (min 200 (String.length out)));
    Run.eq ~show:string_of_int !calls 0);
  (* a failed accept is reported and retried, never the end of the server *)
  Run.register "web: accept loop survives a failing accept, releases the slot, stays bounded" (fun () ->
    Eio_main.run @@ fun _env ->
    let connections = Eio.Semaphore.make 2 in
    let errors = ref [] and pauses = ref 0 and calls = ref 0 and held = ref [] in
    let stop, stopped = Eio.Promise.create () in
    let accept_one ~release =
      incr calls;
      match !calls with
      | 1 | 2 | 3 -> raise (Unix.Unix_error (Unix.EMFILE, "accept", ""))
      | 4 | 5 -> held := release :: !held
      | _ -> Eio.Promise.resolve stopped ()
    in
    Eio.Fiber.first
      (fun () -> W.accept_loop ~connections ~on_error:(fun s -> errors := s :: !errors) ~pause:(fun () -> incr pauses) accept_one)
      (fun () ->
        (* two connections hold both slots: the loop waits in acquire, no sixth accept *)
        Eio.Fiber.yield ();
        Run.eq ~show:string_of_int !calls 5;
        Run.eq ~show:string_of_int (Eio.Semaphore.get_value connections) 0;
        Run.eq ~show:showl !errors [ "Accept"; "Accept"; "Accept" ];
        Run.eq ~show:string_of_int !pauses 3;
        (* one connection ends: its slot lets the next accept run *)
        (List.hd !held) ();
        Eio.Promise.await stop);
    Run.eq ~show:string_of_int !calls 6);
  Run.register "nli: web.nli items are (target ocaml) and shim Nl_rt_web" (fun () ->
    let src = match List.assoc_opt "Web" Nl.Nli.prelude_files with Some s -> s | None -> failwith "no prelude Web" in
    match Nl.Nli.parse ~prelude:true ~file:"web.nli" src with
    | Error ds -> failwith (String.concat "; " (List.map (fun (d : Nl.Diag.t) -> d.message) ds))
    | Ok items ->
        let vals = List.filter_map (function Nl.Nli.NVal { name; attrs; _ } -> Some (name, attrs) | _ -> None) items in
        Run.eq ~show:showl (List.map fst vals)
          [ "method-of"; "host-of"; "host?"; "path-of"; "query-of"; "header?"; "body-of"; "target-of"; "header-all"; "to-ui-method?";
            "status-of"; "mime-of"; "headers-of"; "response-body-of"; "json"; "text"; "empty"; "not-found"; "bad-request"; "respond";
            "with-header"; "by-host"; "form"; "serve"; "serve-flow"; "serve-stdio" ];
        List.iter
          (fun (n, attrs) ->
            if not (List.mem (Nl.Nli.Target "ocaml") attrs) then failwith (n ^ " lacks (target ocaml)");
            (match List.find_map (function Nl.Nli.Shim s -> Some s | _ -> None) attrs with
             | Some s when String.starts_with ~prefix:"Nl_rt_web." s -> ()
             | _ -> failwith (n ^ " has no Nl_rt_web shim"));
            let serving = List.mem n [ "serve"; "serve-flow"; "serve-stdio" ] in
            Run.eq ~show:(fun b -> Printf.sprintf "%s pure=%b" n b) (List.mem Nl.Nli.Pure attrs) (not serving))
          vals;
        List.iter
          (function
            | Nl.Nli.NType { name; attrs; _ } -> if not (List.mem (Nl.Nli.Target "ocaml") attrs) then failwith (name ^ " lacks (target ocaml)")
            | _ -> ())
          items;
        let root = Nl.Env.prelude () in
        let m = Hashtbl.find root.modules "Web" in
        let ty n = Nl.Ty.to_string (Nl.Ty.instantiate 1 (Hashtbl.find m.values n).scheme) in
        Run.eq ~show:Fun.id (ty "host-of") "(-> Web.request Req.text)";
        Run.eq ~show:Fun.id (ty "path-of") "(-> Web.request (list Req.text))";
        Run.eq ~show:Fun.id (ty "query-of") "(-> Web.request (list (tuple Req.text Req.text)))";
        Run.eq ~show:Fun.id (ty "header?") "(-> Web.request string (option Req.text))";
        Run.eq ~show:Fun.id (ty "body-of") "(-> Web.request Req.text)";
        Run.eq ~show:Fun.id (ty "target-of") "(-> Web.request Req.text)";
        Run.eq ~show:Fun.id (ty "header-all") "(-> Web.request string (list Req.text))";
        Run.eq ~show:Fun.id (ty "respond") "(-> int string string Web.response)";
        Run.eq ~show:Fun.id (ty "form") "(-> Web.request (result (list (tuple Req.text Req.text)) Web.form-error))";
        Run.eq ~show:Fun.id (ty "to-ui-method?") "(-> Web.method (option Ui.method))");
  (* request text stays request text; a gate reaches string *)
  Run.register "web: request fields are Req.text at the nl boundary" (fun () ->
    let codes = Testlib.codes in
    Run.eq ~show:showl (codes "(fn f ((r : Web.request)) : string (Web.body-of r))") [ "type/mismatch" ];
    Run.eq ~show:showl (codes "(fn f ((r : Web.request)) : string (Web.host-of r))") [ "type/mismatch" ];
    Run.eq ~show:showl (codes "(fn f ((r : Web.request)) : (list string) (Web.path-of r))") [ "type/mismatch" ];
    Run.eq ~show:showl (codes "(fn f ((r : Web.request)) : (option string) (Web.header? r \"x\"))") [ "type/mismatch" ];
    Run.eq ~show:showl (codes "(fn f ((r : Web.request)) : bool (match (Req.json? (Web.body-of r)) ((Some _) true) (None false)))") [];
    Run.eq ~show:showl (codes "(fn f ((r : Web.request)) : string (match (Web.host? r) ((Some h) h) (None \"\")))") [];
    Run.eq ~show:showl
      (codes "(fn f ((r : Web.request)) : Web.response (match (Web.path-of r) ([s] (match (Req.segment? s) ((Some t) (Web.text 200 t)) (None Web.not-found))) (_ (Web.bad-request \"x\"))))")
      [])

(* web.nli sentences that need the runtime, each test named by the sentence it pins. The
   serving hook makes an abort raise (as inside a Web handler) instead of exiting the runner, as test_route does *)
let abort_of = Testlib.abort_of

(* a network whose listen records the backlog it is given and then fails, so the backlog is observed
   without a socket (the failure is the listen guard's abort) *)
let recording_net (seen : int list ref) : Nl_rt_eio.net =
  let module N = struct
    type t = int list ref
    type tag = [ `Unix | `Generic ]

    let listen t ~reuse_addr:_ ~reuse_port:_ ~backlog ~sw:_ _ =
      t := backlog :: !t;
      failwith "no socket in a unit test"

    let connect _ ~sw:_ _ = failwith "no connect in a unit test"
    let datagram_socket _ ~reuse_addr:_ ~reuse_port:_ ~sw:_ _ = failwith "no datagram in a unit test"
    let getaddrinfo _ ~service:_ _ = []
    let getnameinfo _ _ = failwith "no getnameinfo in a unit test"
  end in
  Eio.Resource.T (seen, Eio.Net.Pi.network (module N))

(* one connection over a string source and a buffer sink (no socket): what was written *)
let over_string ?on_error handler input =
  let b = Buffer.create 256 in
  W.serve_flow ~test_mark:(fun () -> false) ?on_error (Eio.Flow.string_source input) (Eio.Flow.buffer_sink b) handler;
  Buffer.contents b

let init_parity () =
  Run.register "web: target-of is the request-line target as received" (fun () ->
    let t ?meth target = match parse ?meth target with Some r -> W.target_of r | None -> "400" in
    List.iter (fun target -> Run.eq ~show:Fun.id (t target) target) [ "/a/b/?x=1&y"; "/about/"; "//x"; "/a%2Cb%20c" ];
    Run.eq ~show:Fun.id (t ~meth:W.Options "*") "*";
    (match parse "/a%2Cb%20c" with Some r -> Run.eq ~show:showl r.W.path [ "a,b c" ] | None -> failwith "refused");
    (* through the server: the handler reads the raw target *)
    let out = exchange (fun r -> W.text 200 (W.target_of r)) (get "/a/b/?x=1&y") in
    Run.eq (String.ends_with ~suffix:"\r\n\r\n/a/b/?x=1&y" out) true);
  Run.register "web: a decoded / inside a segment is 400 before any handler" (fun () ->
    refused 400 (get "/a%2Fb");
    refused 400 (get "/..%2F..");
    let out = exchange ~shut_first:false echo (get "/a%2Fb") in
    contains out "\r\n\r\nbad request");
  Run.register "web: header-all keeps every value in order, [] when absent; header? is its head" (fun () ->
    match parse ~headers:[ ("Host", "h"); ("Via", "1.1 a"); ("X-O", "o"); ("via", "1.0 b"); ("VIA", "2 c") ] "/" with
    | None -> failwith "refused"
    | Some r ->
        Run.eq ~show:showl (W.header_all r "via") [ "1.1 a"; "1.0 b"; "2 c" ];
        Run.eq ~show:showl (W.header_all r "VIA") [ "1.1 a"; "1.0 b"; "2 c" ];
        Run.eq ~show:showl (W.header_all r "nope") [];
        Run.eq (W.header_opt r "via") (Some "1.1 a");
        Run.eq (W.header_opt r "via") (Some (List.hd (W.header_all r "via"))));
  Run.register "web: respond takes any status in 200..599 and checks its mime" (fun () ->
    List.iter
      (fun st ->
        Run.eq ~show:Fun.id (abort_of (fun () -> W.respond st "text/plain" "x")) "no abort";
        let r = W.respond st "text/plain" "x" in
        Run.eq (W.status_of r, W.mime_of r, W.headers_of r, W.response_body_of r) (st, "text/plain", [], "x"))
      [ 206; 308; 420; 599 ];
    Run.eq ~show:Fun.id (abort_of (fun () -> W.respond 199 "text/plain" "")) "nl: Web: status 199 is not in 200..599";
    Run.eq ~show:Fun.id (abort_of (fun () -> W.respond 600 "text/plain" "")) "nl: Web: status 600 is not in 200..599";
    List.iter
      (fun m -> Run.eq ~show:Fun.id (abort_of (fun () -> W.respond 200 m "")) "nl: Web.respond: the mime holds CR, LF or NUL")
      [ "text/plain\r"; "a\nb"; "a\000b" ];
    Run.eq ~show:Fun.id (abort_of (fun () -> W.respond 200 "" "")) "no abort";
    (* the reason phrase comes from the table, "" for an unlisted status *)
    let line st = let out = exchange (fun _ -> W.respond st "text/plain" "x") (get "/") in String.sub out 0 (String.index out '\n' + 1) in
    Run.eq ~show:String.escaped (line 206) "HTTP/1.1 206 Partial Content\r\n";
    Run.eq ~show:String.escaped (line 308) "HTTP/1.1 308 Permanent Redirect\r\n";
    Run.eq ~show:String.escaped (line 420) "HTTP/1.1 420 \r\n";
    Run.eq ~show:String.escaped (line 599) "HTTP/1.1 599 \r\n";
    (* a 204 or 304 body is dropped: content-type written, no content-length, no body, as
       [text 304] *)
    List.iter
      (fun (name, r) ->
        Run.eq ~show:(fun s -> name ^ ": " ^ String.escaped s) (exchange (fun _ -> r) (get "/"))
          (Printf.sprintf "HTTP/1.1 %d %s\r\ncontent-type: %s\r\n\r\n" (W.status_of r) (if W.status_of r = 204 then "No Content" else "Not Modified") (W.mime_of r)))
      [ ("respond 304", W.respond 304 "text/plain" "x"); ("respond 204", W.respond 204 "text/plain" "x"); ("text 304", W.text 304 "x") ]);
  Run.register "web: the Web backlog is 128, Nl_rt_eio.listen's default 16" (fun () ->
    Run.eq ~show:string_of_int W.default_backlog 128;
    Eio_main.run @@ fun env ->
    let seen = ref [] in
    let net = recording_net seen in
    Eio.Switch.run (fun sw ->
        Run.eq ~show:Fun.id (abort_of (fun () -> Nl_rt_eio.listen sw net "127.0.0.1" 0))
          "nl: listen on 127.0.0.1:0: Failure(\"no socket in a unit test\")";
        ignore (abort_of (fun () -> Nl_rt_eio.listen ~backlog:7 sw net "127.0.0.1" 0));
        ignore (abort_of (fun () -> W.serve ~net ~clock:(Eio.Stdenv.clock env) ~sw ~host:"127.0.0.1" ~port:0 echo));
        ignore (abort_of (fun () -> W.serve ~backlog:3 ~net ~clock:(Eio.Stdenv.clock env) ~sw ~host:"127.0.0.1" ~port:0 echo)));
    Run.eq ~show:(fun l -> showl (List.map string_of_int l)) (List.rev !seen) [ 16; 7; 128; 3 ]);
  Run.register "web: serve-env's backlog default is 128" (fun () ->
    Eio_main.run @@ fun env ->
    let seen = ref [] in
    let net = recording_net seen in
    let env' : Eio_unix.Stdenv.base =
      object
        method stdin = env#stdin
        method stdout = env#stdout
        method stderr = env#stderr
        method net = net
        method domain_mgr = env#domain_mgr
        method process_mgr = env#process_mgr
        method clock = env#clock
        method mono_clock = env#mono_clock
        method fs = env#fs
        method cwd = env#cwd
        method secure_random = env#secure_random
        method debug = env#debug
        method backend_id = env#backend_id
      end
    in
    ignore (abort_of (fun () -> W.serve_env env' ~host:"127.0.0.1" ~port:0 echo));
    ignore (abort_of (fun () -> W.serve_env env' ~host:"127.0.0.1" ~port:0 ~backlog:5 echo));
    Run.eq ~show:(fun l -> showl (List.map string_of_int l)) (List.rev !seen) [ 128; 5 ]);
  Run.register "web: an abort in a fiber forked on the program's switch is not contained: Aborted ends that switch" (fun () ->
    let seen = ref [] and handled = ref 0 in
    let out = Buffer.create 64 in
    let outcome =
      Eio_main.run @@ fun _ ->
      match
        Eio.Switch.run (fun outer ->
            let handler _ =
              incr handled;
              Nl_rt_eio.fork outer (fun () -> Nl_rt.abort "nl: detached abort");
              W.text 200 "ok"
            in
            W.serve_flow ~test_mark:(fun () -> false) ~on_error:(fun s -> seen := s :: !seen)
              (Eio.Flow.string_source (get "/one" ^ get "/two")) (Eio.Flow.buffer_sink out) handler)
      with
      | () -> "returned"
      | exception Nl_rt.Aborted m -> "Aborted: " ^ m
    in
    Run.eq ~show:Fun.id outcome "Aborted: nl: detached abort";
    Run.eq ~show:showl !seen [];
    (* over a socketpair, as a served connection: the reply's write is cancelled, nothing reaches the client *)
    let seen = ref [] and handled = ref 0 and outcome = ref "returned" in
    let a, b = Unix.socketpair Unix.PF_UNIX Unix.SOCK_STREAM 0 in
    let got =
      Eio_main.run @@ fun _ ->
      Eio.Switch.run @@ fun sw ->
      let srv = Eio_unix.Net.import_socket_stream ~sw ~close_unix:true a in
      let cli = Eio_unix.Net.import_socket_stream ~sw ~close_unix:true b in
      let got = ref "" in
      Eio.Fiber.both
        (fun () ->
          (try
             Eio.Switch.run (fun outer ->
                 let handler _ =
                   incr handled;
                   Nl_rt_eio.fork outer (fun () -> Nl_rt.abort "nl: detached abort");
                   W.text 200 "ok"
                 in
                 W.serve_flow ~test_mark:(fun () -> false) ~on_error:(fun s -> seen := s :: !seen)
                   (srv :> Eio.Flow.source_ty Eio.Resource.t) (srv :> Eio.Flow.sink_ty Eio.Resource.t) handler)
           with Nl_rt.Aborted m -> outcome := "Aborted: " ^ m);
          try Eio.Flow.shutdown srv `All with Eio.Io _ -> ())
        (fun () ->
          (try Eio.Flow.copy_string (get "/one" ^ get "/two") cli with Eio.Io _ -> ());
          got := Eio.Buf_read.(parse_exn take_all) ~max_size:1_000_000 cli);
      !got
    in
    Run.eq ~show:Fun.id !outcome "Aborted: nl: detached abort";
    Run.eq ~show:showl !seen [];
    Run.eq ~show:string_of_int !handled 1;
    Run.eq ~show:String.escaped got "");
  Run.register "web: an abort inside a handler-local Switch.run is contained: 500 and on_error Aborted" (fun () ->
    let seen = ref [] in
    let handler _ =
      Eio.Switch.run (fun sw -> Nl_rt_eio.fork sw (fun () -> Nl_rt.abort "nl: local abort"));
      W.text 200 "ok"
    in
    let out, err =
      capture_stderr (fun () -> Eio_main.run @@ fun _ -> over_string ~on_error:(fun s -> seen := s :: !seen) handler (get "/one" ^ get "/two"))
    in
    Run.eq ~show:showl !seen [ "Aborted" ];
    contains out "HTTP/1.1 500 Internal Server Error\r\ncontent-length: 0\r\nconnection: close\r\n\r\n";
    Run.eq ~show:string_of_int (count out "HTTP/1.1 ") 1;
    contains err "nl: local abort")

let init_group () =
  Run.register "web: a response status outside 200..599 aborts" (fun () ->
    Run.eq ~show:Fun.id (abort_of (fun () -> W.json 199 "{}")) "nl: Web: status 199 is not in 200..599";
    Run.eq ~show:Fun.id (abort_of (fun () -> W.text 600 "")) "nl: Web: status 600 is not in 200..599";
    Run.eq ~show:Fun.id (abort_of (fun () -> W.empty 100)) "nl: Web: status 100 is not in 200..599";
    Run.eq ~show:Fun.id (abort_of (fun () -> W.empty 200)) "no abort";
    Run.eq ~show:Fun.id (abort_of (fun () -> W.empty 599)) "no abort");
  Run.register "web: with-header aborts on a non-token name, CR LF or NUL in the value, and the server's own headers" (fun () ->
    let r = W.empty 204 in
    let aborts name value = if abort_of (fun () -> W.with_header name value r) = "no abort" then failwith (Printf.sprintf "%S: %S not refused" name value) in
    List.iter (fun n -> aborts n "v") [ ""; "x y"; "x:y"; "x\r" ];
    List.iter (fun v -> aborts "x" v) [ "a\rb"; "a\nb"; "a\000b" ];
    List.iter (fun n -> aborts n "1") [ "content-length"; "Transfer-Encoding"; "Connection" ];
    Run.eq ~show:Fun.id (abort_of (fun () -> W.with_header "x-ok" "a b" r)) "no abort");
  Run.register "web: body-of is empty when the request had neither Content-Length nor Transfer-Encoding" (fun () ->
    let out = exchange echo (get "/p") in
    Run.eq (String.ends_with ~suffix:"\r\n\r\nh|p|" out) true;
    Run.eq ~show:string_of_int (count out "HTTP/1.1 200 OK") 1);
  Run.register "web: the default max-body is 1 MiB" (fun () ->
    Run.eq ~show:string_of_int W.default_max_body 1048576;
    let ok = exchange echo ("POST /b HTTP/1.1\r\nHost: h\r\nContent-Length: 1048576\r\n\r\n" ^ String.make 1048576 'm') in
    if not (String.starts_with ~prefix:"HTTP/1.1 200 OK\r\n" ok) then failwith (String.sub ok 0 (min 200 (String.length ok)));
    let big = exchange ~shut_first:false echo "POST /b HTTP/1.1\r\nHost: h\r\nContent-Length: 1048577\r\n\r\n" in
    if not (String.starts_with ~prefix:"HTTP/1.1 413 Content Too Large\r\n" big) then failwith big;
    contains big "connection: close");
  Run.register "web: Expect: 100-continue is not answered" (fun () ->
    let out = exchange echo "POST /e HTTP/1.1\r\nHost: h\r\nExpect: 100-continue\r\nContent-Length: 2\r\n\r\nab" in
    lacks out "100 Continue";
    Run.eq (String.starts_with ~prefix:"HTTP/1.1 200 OK\r\n" out) true;
    Run.eq ~show:string_of_int (count out "HTTP/1.1 ") 1);
  Run.register "web: serve's default max-connections is 1024" (fun () ->
    Run.eq ~show:string_of_int W.default_max_connections 1024);
  (* a handler may fan out with Fiber.map and bound a step with with-timeout? *)
  Run.register "web: a handler using Fiber.map over two items answers 200 in order" (fun () ->
    let out =
      exchange_env
        (fun env ->
          let c = Eio.Stdenv.clock env in
          fun (r : W.request) ->
            let parts = Nl_rt_eio.fiber_map (fun (s, d) -> Nl_rt_eio.clock_sleep c d; s) [ (String.concat "/" r.W.path, 20_000); ("two", 0) ] in
            W.text 200 (String.concat "+" parts))
        (get "/one")
    in
    contains out "HTTP/1.1 200 OK";
    contains out "one+two");
  Run.register "web: a handler using with-timeout? (Some) answers 200" (fun () ->
    let out =
      exchange_env
        (fun env ->
          let c = Eio.Stdenv.clock env in
          fun (r : W.request) ->
            match Nl_rt_eio.with_timeout_opt c 5_000_000 (fun () -> "in time " ^ String.concat "/" r.W.path) with
            | Some s -> W.text 200 s
            | None -> W.text 504 "late")
        (get "/t")
    in
    contains out "HTTP/1.1 200 OK";
    contains out "in time t");
  init_parity ()
