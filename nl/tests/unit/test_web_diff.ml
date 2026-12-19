(* the request accessors of cohttp (the reader cohttp-eio's own server uses,
   Cohttp.Request.Private.Make (Cohttp_eio.Private.IO), cohttp-eio io.ml:38) against Nl_rt_web on the same raw bytes.
   Nothing connects: cohttp reads Eio.Buf_read.of_string, serve_flow reads Eio.Flow.string_source and writes a buffer
   sink. Every row pins both views and the relation between them; a row whose observation differs fails. cohttp,
   cohttp-eio, http and uri are test dependencies ({with-test} in nl.opam).

   A view is a whole connection. The cohttp side reads requests the way Cohttp_eio.Server.callback
   does (server.ml read/callback): a request whose [Http.Request.has_body] is not [`No] has its body read with the
   cohttp body reader (a handler that reads its body), a GET's body is never read (has_body is [`No] for GET), and the
   loop goes on while [Cohttp.Request.is_keep_alive]. Its path is [Uri.pct_decode (Uri.path (Uri.of_string resource))]
   and its query [Uri.query] with each value list joined by [,]. The Web side keeps every
   handler call and every response written on the connection. *)

module W = Nl_rt_web
module C = Cohttp.Request.Private.Make (Cohttp_eio.Private.IO)

let opt = function Some s -> Printf.sprintf "%S" s | None -> "-"
let strs l = "[" ^ String.concat ";" (List.map (Printf.sprintf "%S") l) ^ "]"
let pairs l = "[" ^ String.concat ";" (List.map (fun (k, v) -> Printf.sprintf "%S=%S" k v) l) ^ "]"

(* a body as shown: quoted when short, its length otherwise *)
let show_body b = if String.length b <= 32 then Printf.sprintf "%S" b else Printf.sprintf "<%d bytes>" (String.length b)

(* the cohttp view: the requests read in order, then why the reading stopped *)
type creq = {
  c_meth : string;
  resource : string;
  version : string;
  c_host : string option;
  c_via : string option;
  c_path : string;
  c_query : (string * string) list;
  keep : bool;
  c_body : string;
}

type cstop =
  | C_eof
  | C_invalid of string
  | C_raises of string  (** cohttp's reader raised: pinned, not guessed (an empty Host value) *)
  | C_closed  (** the last request was not keep-alive: Server.callback reads no further *)

type cview = { reqs : creq list; stop : cstop }

let drain reader =
  let b = Buffer.create 64 in
  let rec go () =
    match C.read_body_chunk reader with
    | Cohttp.Transfer.Chunk s ->
        Buffer.add_string b s;
        go ()
    | Cohttp.Transfer.Final_chunk s -> Buffer.add_string b s
    | Cohttp.Transfer.Done -> ()
  in
  go ();
  Buffer.contents b

let cohttp raw =
  let ic = Eio.Buf_read.of_string raw in
  let rec go acc =
    let stop s = { reqs = List.rev acc; stop = s } in
    match C.read ic with
    | exception e -> stop (C_raises (Printexc.to_string e))
    | `Eof -> stop C_eof
    | `Invalid m -> stop (C_invalid m)
    | `Ok (r : Http.Request.t) -> (
        match match Http.Request.has_body r with `No -> "" | `Yes | `Unknown -> drain (C.make_body_reader r ic) with
        | exception e -> stop (C_raises ("body: " ^ Printexc.to_string e))
        | body ->
            let h = Http.Request.headers r in
            let u = Uri.of_string (Http.Request.resource r) in
            let q =
              { c_meth = Http.Method.to_string (Http.Request.meth r);
                resource = Http.Request.resource r;
                version = Http.Version.to_string (Http.Request.version r);
                c_host = Http.Header.get h "host";
                c_via = Http.Header.get h "via";
                c_path = Uri.pct_decode (Uri.path u);
                c_query = List.map (fun (k, vs) -> (k, String.concat "," vs)) (Uri.query u);
                keep = Http.Request.is_keep_alive r;
                c_body = body }
            in
            if q.keep then go (q :: acc) else { reqs = List.rev (q :: acc); stop = C_closed })
  in
  go []

let show_creq c =
  Printf.sprintf "Ok %s %S %s host=%s via=%s path=%S query=%s keep=%b%s" c.c_meth c.resource c.version (opt c.c_host) (opt c.c_via) c.c_path
    (pairs c.c_query) c.keep (if c.c_body = "" then "" else " body=" ^ show_body c.c_body)

let show_stop = function C_invalid m -> Printf.sprintf "Invalid %S" m | C_eof -> "Eof" | C_raises e -> "raises " ^ e | C_closed -> "closed"
let show_c v = String.concat " | " (List.map show_creq v.reqs @ [ show_stop v.stop ])

(* the Web view: every handler call, every response written on the connection *)
type wcall = {
  meth : string;
  target : string;
  host_of : string;
  host_opt : string option;
  path : string list;
  query : (string * string) list;
  via_first : string option;
  via_all : string list;
  body : string;
}

type wresp = { status : int; cl : string option; close : bool; rbody : string }
type wview = { calls : wcall list; resps : wresp list }

let meth_name = function
  | W.Get -> "GET" | W.Head -> "HEAD" | W.Post -> "POST" | W.Put -> "PUT" | W.Patch -> "PATCH" | W.Delete -> "DELETE"
  | W.Options -> "OPTIONS" | W.Other m -> m

let find_from hay needle i =
  let n = String.length needle and h = String.length hay in
  let rec go j = if j + n > h then None else if String.sub hay j n = needle then Some j else go (j + 1) in
  go i

(* the responses in [out], in order. A body is content-length bytes, except where those bytes are absent or are the
   next status line (a HEAD response keeps its content-length and drops its body) *)
let responses out =
  let n = String.length out in
  let rec go i acc =
    if i >= n then List.rev acc
    else
      match find_from out "\r\n\r\n" i with
      | None -> failwith ("an unterminated response head: " ^ String.escaped (String.sub out i (n - i)))
      | Some e ->
          let lines = String.split_on_char '\n' (String.sub out i (e - i)) in
          let lines = List.map (fun l -> if String.ends_with ~suffix:"\r" l then String.sub l 0 (String.length l - 1) else l) lines in
          let status = match lines with l :: _ when String.length l >= 12 && String.sub l 0 9 = "HTTP/1.1 " -> int_of_string (String.sub l 9 3) | _ -> failwith ("not a status line at " ^ string_of_int i) in
          let hs = List.filter_map (fun l -> match String.index_opt l ':' with Some j -> Some (String.lowercase_ascii (String.sub l 0 j), String.trim (String.sub l (j + 1) (String.length l - j - 1))) | None -> None) (List.tl lines) in
          let cl = List.assoc_opt "content-length" hs in
          let start = e + 4 in
          let next_status = start + 9 <= n && String.sub out start 9 = "HTTP/1.1 " in
          let blen = match cl with Some c -> let k = int_of_string c in if k <= n - start && not (k > 0 && next_status) then k else 0 | None -> 0 in
          go (start + blen) ({ status; cl; close = List.assoc_opt "connection" hs = Some "close"; rbody = String.sub out start blen } :: acc)
  in
  go 0 []

let web ?(raises = false) raw =
  let calls = ref [] in
  let handler r =
    calls :=
      { meth = meth_name (W.method_of r);
        target = W.target_of r;
        host_of = W.host_of r;
        host_opt = W.host_opt r;
        path = W.path_of r;
        query = W.query_of r;
        via_first = W.header_opt r "via";
        via_all = W.header_all r "via";
        body = W.body_of r }
      :: !calls;
    if raises then failwith "the handler raised";
    W.text 200 "ok"
  in
  let b = Buffer.create 256 in
  W.serve_flow ~test_mark:(fun () -> false) ~on_error:ignore (Eio.Flow.string_source raw) (Eio.Flow.buffer_sink b) handler;
  { calls = List.rev !calls; resps = responses (Buffer.contents b) }

let show_call w =
  Printf.sprintf "%s %S host-of=%S host?=%s path=%s query=%s via?=%s via*=%s%s" w.meth w.target w.host_of (opt w.host_opt) (strs w.path)
    (pairs w.query) (opt w.via_first) (strs w.via_all) (if w.body = "" then "" else " body=" ^ show_body w.body)

let show_resp r =
  Printf.sprintf "%d%s%s %s" r.status (match r.cl with Some c -> " cl=" ^ c | None -> "") (if r.close then " close" else "") (show_body r.rbody)

let show_w v = String.concat " | " (List.map show_call v.calls) ^ " => " ^ String.concat " | " (List.map show_resp v.resps)

(* the relation between the views. Request i of cohttp is compared with handler call i and response i of Web; a
   response beyond the handler calls is a refusal (Web closes after one) *)
type rel =
  | Equal  (** every compared field agrees: method, target = resource, host, via, path, query, keep-alive, body *)
  | Web_refuses of int  (** cohttp read the request, Web answered this status before any handler *)
  | Both_refuse of int  (** cohttp stopped (Invalid, Eof or an exception) where Web answered this status *)
  | Cohttp_refuses  (** cohttp stopped where Web called the handler *)
  | Method_differs
  | Target_differs  (** target-of differs from cohttp's resource *)
  | Host_normalised of string  (** host-of (this value) differs from cohttp's raw Host value *)
  | Header_first_vs_last  (** header? via (the first value) differs from Header.get via (the last) *)
  | Path_differs of string * string  (** cohttp's decoded Uri.path, "/" ^ path-of joined by "/" *)
  | Query_differs of string * string  (** cohttp's Uri.query (values joined by ","), query-of *)
  | Keep_alive_differs of bool * bool  (** Cohttp.Request.is_keep_alive (the version's default or Connection), Web kept the connection open *)
  | Body_differs of string * string  (** the body cohttp read, body-of *)
  | Requests_differ of int * int  (** on a connection with two requests or more: cohttp's requests read, Web's handler calls *)

let show_rel = function
  | Equal -> "Equal"
  | Web_refuses s -> Printf.sprintf "Web_refuses %d" s
  | Both_refuse s -> Printf.sprintf "Both_refuse %d" s
  | Cohttp_refuses -> "Cohttp_refuses"
  | Method_differs -> "Method_differs"
  | Target_differs -> "Target_differs"
  | Host_normalised h -> Printf.sprintf "Host_normalised %S" h
  | Header_first_vs_last -> "Header_first_vs_last"
  | Path_differs (a, b) -> Printf.sprintf "Path_differs (%S, %S)" a b
  | Query_differs (a, b) -> Printf.sprintf "Query_differs (%S, %S)" a b
  | Keep_alive_differs (a, b) -> Printf.sprintf "Keep_alive_differs (%b, %b)" a b
  | Body_differs (a, b) -> Printf.sprintf "Body_differs (%S, %S)" a b
  | Requests_differ (a, b) -> Printf.sprintf "Requests_differ (%d, %d)" a b

let show_rels l = String.concat " + " (List.map show_rel l)

(* a relation list as OCaml source, so a failing table prints the rows it observed *)
let ml_rels l = "[ " ^ String.concat "; " (List.map show_rel l) ^ " ]"

let pair_facts (c : creq) (w : wcall) (r : wresp) =
  let wpath = "/" ^ String.concat "/" w.path in
  List.concat
    [ (if c.c_meth <> w.meth then [ Method_differs ] else []);
      (if c.resource <> w.target then [ Target_differs ] else []);
      (if Option.value c.c_host ~default:"" <> w.host_of then [ Host_normalised w.host_of ] else []);
      (if c.c_via <> w.via_first then [ Header_first_vs_last ] else []);
      (if c.c_path <> wpath then [ Path_differs (c.c_path, wpath) ] else []);
      (if c.c_query <> w.query then [ Query_differs (pairs c.c_query, pairs w.query) ] else []);
      (if c.keep <> not r.close then [ Keep_alive_differs (c.keep, not r.close) ] else []);
      (if c.c_body <> w.body then [ Body_differs (show_body c.c_body, show_body w.body) ] else []) ]

let relate (c : cview) (w : wview) =
  let nc = List.length c.reqs and nw = List.length w.calls in
  let compared = List.concat (List.init (min nc nw) (fun i -> pair_facts (List.nth c.reqs i) (List.nth w.calls i) (List.nth w.resps i))) in
  let ends =
    if List.length w.resps > nw then
      let s = (List.nth w.resps nw).status in
      [ (if nc > nw then Web_refuses s else Both_refuse s) ]
    else if nc < nw then [ Cohttp_refuses ]
    else []
  in
  let counts = if max nc nw >= 2 && nc <> nw then [ Requests_differ (nc, nw) ] else [] in
  match List.sort_uniq compare (ends @ compared @ counts) with [] -> [ Equal ] | l -> l

(* one row: its name, the raw request, whether the handler raises, the cohttp view, the Web view, the relation *)
type row = { name : string; raw : string; raises : bool; cohttp_v : string; web_v : string; rel : rel list }

(* the two raws too long to print *)
let big_body = "POST /f HTTP/1.1\r\nHost: example.com\r\nContent-Length: 1048577\r\n\r\n" ^ String.make 1_048_577 'a'
let big_head = "GET /about HTTP/1.1\r\nHost: example.com\r\nX-Big: " ^ String.make 70_000 'b' ^ "\r\n\r\n"
let ml_raw raw = if raw == big_body then "big_body" else if raw == big_head then "big_head" else Printf.sprintf "%S" raw

let check_row (r : row) =
  let c = cohttp r.raw and w = web ~raises:r.raises r.raw in
  let got_c = show_c c and got_w = show_w w and got_r = relate c w in
  if got_c <> r.cohttp_v || got_w <> r.web_v || got_r <> r.rel then
    Some
      (Printf.sprintf "    { name = %S; raw = %s; raises = %b;\n      cohttp_v = %S;\n      web_v = %S;\n      rel = %s };" r.name (ml_raw r.raw) r.raises got_c got_w (ml_rels got_r))
  else None

let req ?(meth = "GET") ?(version = "HTTP/1.1") ?(host = Some "example.com") ?(extra = "") target =
  Printf.sprintf "%s %s %s\r\n%s%s\r\n" meth target version (match host with Some h -> "Host: " ^ h ^ "\r\n" | None -> "") extra

(* the grid axes: hosts and request targets *)
let hosts = [ Some "example.com"; Some "www.example.com"; Some "example.test:1337"; Some "sub.example.test"; Some ""; Some ".bad"; Some "example.com:8080"; None ]

let resources =
  [ "/"; "/about"; "/about.htm"; "/about/"; "/folder"; "/folder/"; "/folder/index.htm"; "/folder/index"; "/img.jpg";
    "/pic.png"; "/real.jpg"; "/clip.mp4"; "/clip.mov"; "/style.css"; "/app.js"; "/node_modules/x.js"; "/.well-known/x";
    "/.git/config"; "/old.htm"; "/old"; "/evil.php"; "/x.ini"; "/x.sql"; "/x.log"; "/wp-admin"; "/../etc/passwd"; "/a%20b";
    "/docs/fr"; "/fr"; "/evil.php/fr"; "/)odd.name/x"; "/sitemap.xml"; "/robots.txt"; "/tiles/1/2/3"; "/?ping";
    "/about?preview=1"; "http://example.com/about"; "/index.htm"; "/index"; "/page.html"; "/gone.html"; "/redir"; "/About" ]

let host_name = function Some h -> Printf.sprintf "host %S" h | None -> "no host"

(* OBSERVED: the host axis, each host with GET /about *)
let host_rows : (string option * string * string * rel list) list =
  [
    (Some "example.com",
     "Ok GET \"/about\" HTTP/1.1 host=\"example.com\" via=- path=\"/about\" query=[] keep=true | Eof",
     "GET \"/about\" host-of=\"example.com\" host?=\"example.com\" path=[\"about\"] query=[] via?=- via*=[] => 200 cl=2 \"ok\"",
     [ Equal ]);
    (Some "www.example.com",
     "Ok GET \"/about\" HTTP/1.1 host=\"www.example.com\" via=- path=\"/about\" query=[] keep=true | Eof",
     "GET \"/about\" host-of=\"www.example.com\" host?=\"www.example.com\" path=[\"about\"] query=[] via?=- via*=[] => 200 cl=2 \"ok\"",
     [ Equal ]);
    (Some "example.test:1337",
     "Ok GET \"/about\" HTTP/1.1 host=\"example.test:1337\" via=- path=\"/about\" query=[] keep=true | Eof",
     "GET \"/about\" host-of=\"example.test\" host?=\"example.test\" path=[\"about\"] query=[] via?=- via*=[] => 200 cl=2 \"ok\"",
     [ Host_normalised "example.test" ]);
    (Some "sub.example.test",
     "Ok GET \"/about\" HTTP/1.1 host=\"sub.example.test\" via=- path=\"/about\" query=[] keep=true | Eof",
     "GET \"/about\" host-of=\"sub.example.test\" host?=\"sub.example.test\" path=[\"about\"] query=[] via?=- via*=[] => 200 cl=2 \"ok\"",
     [ Equal ]);
    (Some "",
     "raises Invalid_argument(\"String.sub / Bytes.sub\")",
     " => 400 cl=11 close \"bad request\"",
     [ Both_refuse 400 ]);
    (Some ".bad",
     "Ok GET \"/about\" HTTP/1.1 host=\".bad\" via=- path=\"/about\" query=[] keep=true | Eof",
     " => 400 cl=11 close \"bad request\"",
     [ Web_refuses 400 ]);
    (Some "example.com:8080",
     "Ok GET \"/about\" HTTP/1.1 host=\"example.com:8080\" via=- path=\"/about\" query=[] keep=true | Eof",
     "GET \"/about\" host-of=\"example.com\" host?=\"example.com\" path=[\"about\"] query=[] via?=- via*=[] => 200 cl=2 \"ok\"",
     [ Host_normalised "example.com" ]);
    (None,
     "Ok GET \"/about\" HTTP/1.1 host=- via=- path=\"/about\" query=[] keep=true | Eof",
     " => 400 cl=11 close \"bad request\"",
     [ Web_refuses 400 ]);
  ]

(* OBSERVED: the resource axis, each resource with Host: example.com *)
let resource_rows : (string * string * string * rel list) list =
  [
    ("/",
     "Ok GET \"/\" HTTP/1.1 host=\"example.com\" via=- path=\"/\" query=[] keep=true | Eof",
     "GET \"/\" host-of=\"example.com\" host?=\"example.com\" path=[] query=[] via?=- via*=[] => 200 cl=2 \"ok\"",
     [ Equal ]);
    ("/about",
     "Ok GET \"/about\" HTTP/1.1 host=\"example.com\" via=- path=\"/about\" query=[] keep=true | Eof",
     "GET \"/about\" host-of=\"example.com\" host?=\"example.com\" path=[\"about\"] query=[] via?=- via*=[] => 200 cl=2 \"ok\"",
     [ Equal ]);
    ("/about.htm",
     "Ok GET \"/about.htm\" HTTP/1.1 host=\"example.com\" via=- path=\"/about.htm\" query=[] keep=true | Eof",
     "GET \"/about.htm\" host-of=\"example.com\" host?=\"example.com\" path=[\"about.htm\"] query=[] via?=- via*=[] => 200 cl=2 \"ok\"",
     [ Equal ]);
    ("/about/",
     "Ok GET \"/about/\" HTTP/1.1 host=\"example.com\" via=- path=\"/about/\" query=[] keep=true | Eof",
     "GET \"/about/\" host-of=\"example.com\" host?=\"example.com\" path=[\"about\"] query=[] via?=- via*=[] => 200 cl=2 \"ok\"",
     [ Path_differs ("/about/", "/about") ]);
    ("/folder",
     "Ok GET \"/folder\" HTTP/1.1 host=\"example.com\" via=- path=\"/folder\" query=[] keep=true | Eof",
     "GET \"/folder\" host-of=\"example.com\" host?=\"example.com\" path=[\"folder\"] query=[] via?=- via*=[] => 200 cl=2 \"ok\"",
     [ Equal ]);
    ("/folder/",
     "Ok GET \"/folder/\" HTTP/1.1 host=\"example.com\" via=- path=\"/folder/\" query=[] keep=true | Eof",
     "GET \"/folder/\" host-of=\"example.com\" host?=\"example.com\" path=[\"folder\"] query=[] via?=- via*=[] => 200 cl=2 \"ok\"",
     [ Path_differs ("/folder/", "/folder") ]);
    ("/folder/index.htm",
     "Ok GET \"/folder/index.htm\" HTTP/1.1 host=\"example.com\" via=- path=\"/folder/index.htm\" query=[] keep=true | Eof",
     "GET \"/folder/index.htm\" host-of=\"example.com\" host?=\"example.com\" path=[\"folder\";\"index.htm\"] query=[] via?=- via*=[] => 200 cl=2 \"ok\"",
     [ Equal ]);
    ("/folder/index",
     "Ok GET \"/folder/index\" HTTP/1.1 host=\"example.com\" via=- path=\"/folder/index\" query=[] keep=true | Eof",
     "GET \"/folder/index\" host-of=\"example.com\" host?=\"example.com\" path=[\"folder\";\"index\"] query=[] via?=- via*=[] => 200 cl=2 \"ok\"",
     [ Equal ]);
    ("/img.jpg",
     "Ok GET \"/img.jpg\" HTTP/1.1 host=\"example.com\" via=- path=\"/img.jpg\" query=[] keep=true | Eof",
     "GET \"/img.jpg\" host-of=\"example.com\" host?=\"example.com\" path=[\"img.jpg\"] query=[] via?=- via*=[] => 200 cl=2 \"ok\"",
     [ Equal ]);
    ("/pic.png",
     "Ok GET \"/pic.png\" HTTP/1.1 host=\"example.com\" via=- path=\"/pic.png\" query=[] keep=true | Eof",
     "GET \"/pic.png\" host-of=\"example.com\" host?=\"example.com\" path=[\"pic.png\"] query=[] via?=- via*=[] => 200 cl=2 \"ok\"",
     [ Equal ]);
    ("/real.jpg",
     "Ok GET \"/real.jpg\" HTTP/1.1 host=\"example.com\" via=- path=\"/real.jpg\" query=[] keep=true | Eof",
     "GET \"/real.jpg\" host-of=\"example.com\" host?=\"example.com\" path=[\"real.jpg\"] query=[] via?=- via*=[] => 200 cl=2 \"ok\"",
     [ Equal ]);
    ("/clip.mp4",
     "Ok GET \"/clip.mp4\" HTTP/1.1 host=\"example.com\" via=- path=\"/clip.mp4\" query=[] keep=true | Eof",
     "GET \"/clip.mp4\" host-of=\"example.com\" host?=\"example.com\" path=[\"clip.mp4\"] query=[] via?=- via*=[] => 200 cl=2 \"ok\"",
     [ Equal ]);
    ("/clip.mov",
     "Ok GET \"/clip.mov\" HTTP/1.1 host=\"example.com\" via=- path=\"/clip.mov\" query=[] keep=true | Eof",
     "GET \"/clip.mov\" host-of=\"example.com\" host?=\"example.com\" path=[\"clip.mov\"] query=[] via?=- via*=[] => 200 cl=2 \"ok\"",
     [ Equal ]);
    ("/style.css",
     "Ok GET \"/style.css\" HTTP/1.1 host=\"example.com\" via=- path=\"/style.css\" query=[] keep=true | Eof",
     "GET \"/style.css\" host-of=\"example.com\" host?=\"example.com\" path=[\"style.css\"] query=[] via?=- via*=[] => 200 cl=2 \"ok\"",
     [ Equal ]);
    ("/app.js",
     "Ok GET \"/app.js\" HTTP/1.1 host=\"example.com\" via=- path=\"/app.js\" query=[] keep=true | Eof",
     "GET \"/app.js\" host-of=\"example.com\" host?=\"example.com\" path=[\"app.js\"] query=[] via?=- via*=[] => 200 cl=2 \"ok\"",
     [ Equal ]);
    ("/node_modules/x.js",
     "Ok GET \"/node_modules/x.js\" HTTP/1.1 host=\"example.com\" via=- path=\"/node_modules/x.js\" query=[] keep=true | Eof",
     "GET \"/node_modules/x.js\" host-of=\"example.com\" host?=\"example.com\" path=[\"node_modules\";\"x.js\"] query=[] via?=- via*=[] => 200 cl=2 \"ok\"",
     [ Equal ]);
    ("/.well-known/x",
     "Ok GET \"/.well-known/x\" HTTP/1.1 host=\"example.com\" via=- path=\"/.well-known/x\" query=[] keep=true | Eof",
     "GET \"/.well-known/x\" host-of=\"example.com\" host?=\"example.com\" path=[\".well-known\";\"x\"] query=[] via?=- via*=[] => 200 cl=2 \"ok\"",
     [ Equal ]);
    ("/.git/config",
     "Ok GET \"/.git/config\" HTTP/1.1 host=\"example.com\" via=- path=\"/.git/config\" query=[] keep=true | Eof",
     "GET \"/.git/config\" host-of=\"example.com\" host?=\"example.com\" path=[\".git\";\"config\"] query=[] via?=- via*=[] => 200 cl=2 \"ok\"",
     [ Equal ]);
    ("/old.htm",
     "Ok GET \"/old.htm\" HTTP/1.1 host=\"example.com\" via=- path=\"/old.htm\" query=[] keep=true | Eof",
     "GET \"/old.htm\" host-of=\"example.com\" host?=\"example.com\" path=[\"old.htm\"] query=[] via?=- via*=[] => 200 cl=2 \"ok\"",
     [ Equal ]);
    ("/old",
     "Ok GET \"/old\" HTTP/1.1 host=\"example.com\" via=- path=\"/old\" query=[] keep=true | Eof",
     "GET \"/old\" host-of=\"example.com\" host?=\"example.com\" path=[\"old\"] query=[] via?=- via*=[] => 200 cl=2 \"ok\"",
     [ Equal ]);
    ("/evil.php",
     "Ok GET \"/evil.php\" HTTP/1.1 host=\"example.com\" via=- path=\"/evil.php\" query=[] keep=true | Eof",
     "GET \"/evil.php\" host-of=\"example.com\" host?=\"example.com\" path=[\"evil.php\"] query=[] via?=- via*=[] => 200 cl=2 \"ok\"",
     [ Equal ]);
    ("/x.ini",
     "Ok GET \"/x.ini\" HTTP/1.1 host=\"example.com\" via=- path=\"/x.ini\" query=[] keep=true | Eof",
     "GET \"/x.ini\" host-of=\"example.com\" host?=\"example.com\" path=[\"x.ini\"] query=[] via?=- via*=[] => 200 cl=2 \"ok\"",
     [ Equal ]);
    ("/x.sql",
     "Ok GET \"/x.sql\" HTTP/1.1 host=\"example.com\" via=- path=\"/x.sql\" query=[] keep=true | Eof",
     "GET \"/x.sql\" host-of=\"example.com\" host?=\"example.com\" path=[\"x.sql\"] query=[] via?=- via*=[] => 200 cl=2 \"ok\"",
     [ Equal ]);
    ("/x.log",
     "Ok GET \"/x.log\" HTTP/1.1 host=\"example.com\" via=- path=\"/x.log\" query=[] keep=true | Eof",
     "GET \"/x.log\" host-of=\"example.com\" host?=\"example.com\" path=[\"x.log\"] query=[] via?=- via*=[] => 200 cl=2 \"ok\"",
     [ Equal ]);
    ("/wp-admin",
     "Ok GET \"/wp-admin\" HTTP/1.1 host=\"example.com\" via=- path=\"/wp-admin\" query=[] keep=true | Eof",
     "GET \"/wp-admin\" host-of=\"example.com\" host?=\"example.com\" path=[\"wp-admin\"] query=[] via?=- via*=[] => 200 cl=2 \"ok\"",
     [ Equal ]);
    ("/../etc/passwd",
     "Ok GET \"/../etc/passwd\" HTTP/1.1 host=\"example.com\" via=- path=\"/../etc/passwd\" query=[] keep=true | Eof",
     " => 400 cl=11 close \"bad request\"",
     [ Web_refuses 400 ]);
    ("/a%20b",
     "Ok GET \"/a%20b\" HTTP/1.1 host=\"example.com\" via=- path=\"/a b\" query=[] keep=true | Eof",
     "GET \"/a%20b\" host-of=\"example.com\" host?=\"example.com\" path=[\"a b\"] query=[] via?=- via*=[] => 200 cl=2 \"ok\"",
     [ Equal ]);
    ("/docs/fr",
     "Ok GET \"/docs/fr\" HTTP/1.1 host=\"example.com\" via=- path=\"/docs/fr\" query=[] keep=true | Eof",
     "GET \"/docs/fr\" host-of=\"example.com\" host?=\"example.com\" path=[\"docs\";\"fr\"] query=[] via?=- via*=[] => 200 cl=2 \"ok\"",
     [ Equal ]);
    ("/fr",
     "Ok GET \"/fr\" HTTP/1.1 host=\"example.com\" via=- path=\"/fr\" query=[] keep=true | Eof",
     "GET \"/fr\" host-of=\"example.com\" host?=\"example.com\" path=[\"fr\"] query=[] via?=- via*=[] => 200 cl=2 \"ok\"",
     [ Equal ]);
    ("/evil.php/fr",
     "Ok GET \"/evil.php/fr\" HTTP/1.1 host=\"example.com\" via=- path=\"/evil.php/fr\" query=[] keep=true | Eof",
     "GET \"/evil.php/fr\" host-of=\"example.com\" host?=\"example.com\" path=[\"evil.php\";\"fr\"] query=[] via?=- via*=[] => 200 cl=2 \"ok\"",
     [ Equal ]);
    ("/)odd.name/x",
     "Ok GET \"/)odd.name/x\" HTTP/1.1 host=\"example.com\" via=- path=\"/)odd.name/x\" query=[] keep=true | Eof",
     "GET \"/)odd.name/x\" host-of=\"example.com\" host?=\"example.com\" path=[\")odd.name\";\"x\"] query=[] via?=- via*=[] => 200 cl=2 \"ok\"",
     [ Equal ]);
    ("/sitemap.xml",
     "Ok GET \"/sitemap.xml\" HTTP/1.1 host=\"example.com\" via=- path=\"/sitemap.xml\" query=[] keep=true | Eof",
     "GET \"/sitemap.xml\" host-of=\"example.com\" host?=\"example.com\" path=[\"sitemap.xml\"] query=[] via?=- via*=[] => 200 cl=2 \"ok\"",
     [ Equal ]);
    ("/robots.txt",
     "Ok GET \"/robots.txt\" HTTP/1.1 host=\"example.com\" via=- path=\"/robots.txt\" query=[] keep=true | Eof",
     "GET \"/robots.txt\" host-of=\"example.com\" host?=\"example.com\" path=[\"robots.txt\"] query=[] via?=- via*=[] => 200 cl=2 \"ok\"",
     [ Equal ]);
    ("/tiles/1/2/3",
     "Ok GET \"/tiles/1/2/3\" HTTP/1.1 host=\"example.com\" via=- path=\"/tiles/1/2/3\" query=[] keep=true | Eof",
     "GET \"/tiles/1/2/3\" host-of=\"example.com\" host?=\"example.com\" path=[\"tiles\";\"1\";\"2\";\"3\"] query=[] via?=- via*=[] => 200 cl=2 \"ok\"",
     [ Equal ]);
    ("/?ping",
     "Ok GET \"/?ping\" HTTP/1.1 host=\"example.com\" via=- path=\"/\" query=[\"ping\"=\"\"] keep=true | Eof",
     "GET \"/?ping\" host-of=\"example.com\" host?=\"example.com\" path=[] query=[\"ping\"=\"\"] via?=- via*=[] => 200 cl=2 \"ok\"",
     [ Equal ]);
    ("/about?preview=1",
     "Ok GET \"/about?preview=1\" HTTP/1.1 host=\"example.com\" via=- path=\"/about\" query=[\"preview\"=\"1\"] keep=true | Eof",
     "GET \"/about?preview=1\" host-of=\"example.com\" host?=\"example.com\" path=[\"about\"] query=[\"preview\"=\"1\"] via?=- via*=[] => 200 cl=2 \"ok\"",
     [ Equal ]);
    ("http://example.com/about",
     "Ok GET \"http://example.com/about\" HTTP/1.1 host=\"example.com\" via=- path=\"/about\" query=[] keep=true | Eof",
     " => 400 cl=11 close \"bad request\"",
     [ Web_refuses 400 ]);
    ("/index.htm",
     "Ok GET \"/index.htm\" HTTP/1.1 host=\"example.com\" via=- path=\"/index.htm\" query=[] keep=true | Eof",
     "GET \"/index.htm\" host-of=\"example.com\" host?=\"example.com\" path=[\"index.htm\"] query=[] via?=- via*=[] => 200 cl=2 \"ok\"",
     [ Equal ]);
    ("/index",
     "Ok GET \"/index\" HTTP/1.1 host=\"example.com\" via=- path=\"/index\" query=[] keep=true | Eof",
     "GET \"/index\" host-of=\"example.com\" host?=\"example.com\" path=[\"index\"] query=[] via?=- via*=[] => 200 cl=2 \"ok\"",
     [ Equal ]);
    ("/page.html",
     "Ok GET \"/page.html\" HTTP/1.1 host=\"example.com\" via=- path=\"/page.html\" query=[] keep=true | Eof",
     "GET \"/page.html\" host-of=\"example.com\" host?=\"example.com\" path=[\"page.html\"] query=[] via?=- via*=[] => 200 cl=2 \"ok\"",
     [ Equal ]);
    ("/gone.html",
     "Ok GET \"/gone.html\" HTTP/1.1 host=\"example.com\" via=- path=\"/gone.html\" query=[] keep=true | Eof",
     "GET \"/gone.html\" host-of=\"example.com\" host?=\"example.com\" path=[\"gone.html\"] query=[] via?=- via*=[] => 200 cl=2 \"ok\"",
     [ Equal ]);
    ("/redir",
     "Ok GET \"/redir\" HTTP/1.1 host=\"example.com\" via=- path=\"/redir\" query=[] keep=true | Eof",
     "GET \"/redir\" host-of=\"example.com\" host?=\"example.com\" path=[\"redir\"] query=[] via?=- via*=[] => 200 cl=2 \"ok\"",
     [ Equal ]);
    ("/About",
     "Ok GET \"/About\" HTTP/1.1 host=\"example.com\" via=- path=\"/About\" query=[] keep=true | Eof",
     "GET \"/About\" host-of=\"example.com\" host?=\"example.com\" path=[\"About\"] query=[] via?=- via*=[] => 200 cl=2 \"ok\"",
     [ Equal ]);
  ]

(* OBSERVED: the edge cases and the parity cases beyond the grid; the host gate; the framing
   cases, several requests on one connection among them *)
let extra_rows : row list =
  [
    { name = "absolute-form"; raw = "GET http://example.com/about HTTP/1.1\r\nHost: example.com\r\n\r\n"; raises = false;
      cohttp_v = "Ok GET \"http://example.com/about\" HTTP/1.1 host=\"example.com\" via=- path=\"/about\" query=[] keep=true | Eof";
      web_v = " => 400 cl=11 close \"bad request\"";
      rel = [ Web_refuses 400 ] };
    { name = "%zz in the path"; raw = "GET /a%zz HTTP/1.1\r\nHost: example.com\r\n\r\n"; raises = false;
      cohttp_v = "Ok GET \"/a%zz\" HTTP/1.1 host=\"example.com\" via=- path=\"/a%zz\" query=[] keep=true | Eof";
      web_v = " => 400 cl=11 close \"bad request\"";
      rel = [ Web_refuses 400 ] };
    { name = "repeated Host"; raw = "GET /about HTTP/1.1\r\nHost: example.com\r\nHost: other.example\r\n\r\n"; raises = false;
      cohttp_v = "Ok GET \"/about\" HTTP/1.1 host=\"other.example\" via=- path=\"/about\" query=[] keep=true | Eof";
      web_v = " => 400 cl=11 close \"bad request\"";
      rel = [ Web_refuses 400 ] };
    { name = "HTTP/1.1 without Host"; raw = "GET /about HTTP/1.1\r\n\r\n"; raises = false;
      cohttp_v = "Ok GET \"/about\" HTTP/1.1 host=- via=- path=\"/about\" query=[] keep=true | Eof";
      web_v = " => 400 cl=11 close \"bad request\"";
      rel = [ Web_refuses 400 ] };
    { name = "GET with a body"; raw = "GET /about HTTP/1.1\r\nHost: example.com\r\nContent-Length: 3\r\n\r\nabc"; raises = false;
      cohttp_v = "Ok GET \"/about\" HTTP/1.1 host=\"example.com\" via=- path=\"/about\" query=[] keep=true | Eof";
      web_v = " => 400 cl=11 close \"bad request\"";
      rel = [ Web_refuses 400 ] };
    { name = "repeated via"; raw = "GET /about HTTP/1.1\r\nHost: example.com\r\nvia: a\r\nvia: b\r\n\r\n"; raises = false;
      cohttp_v = "Ok GET \"/about\" HTTP/1.1 host=\"example.com\" via=\"b\" path=\"/about\" query=[] keep=true | Eof";
      web_v = "GET \"/about\" host-of=\"example.com\" host?=\"example.com\" path=[\"about\"] query=[] via?=\"a\" via*=[\"a\";\"b\"] => 200 cl=2 \"ok\"";
      rel = [ Header_first_vs_last ] };
    { name = "+ in the path"; raw = "GET /a+b?q=a+b HTTP/1.1\r\nHost: example.com\r\n\r\n"; raises = false;
      cohttp_v = "Ok GET \"/a+b?q=a+b\" HTTP/1.1 host=\"example.com\" via=- path=\"/a+b\" query=[\"q\"=\"a b\"] keep=true | Eof";
      web_v = "GET \"/a+b?q=a+b\" host-of=\"example.com\" host?=\"example.com\" path=[\"a+b\"] query=[\"q\"=\"a b\"] via?=- via*=[] => 200 cl=2 \"ok\"";
      rel = [ Equal ] };
    { name = "trailing /"; raw = "GET /a/b/ HTTP/1.1\r\nHost: example.com\r\n\r\n"; raises = false;
      cohttp_v = "Ok GET \"/a/b/\" HTTP/1.1 host=\"example.com\" via=- path=\"/a/b/\" query=[] keep=true | Eof";
      web_v = "GET \"/a/b/\" host-of=\"example.com\" host?=\"example.com\" path=[\"a\";\"b\"] query=[] via?=- via*=[] => 200 cl=2 \"ok\"";
      rel = [ Path_differs ("/a/b/", "/a/b") ] };
    { name = "//x"; raw = "GET //x HTTP/1.1\r\nHost: example.com\r\n\r\n"; raises = false;
      cohttp_v = "Ok GET \"//x\" HTTP/1.1 host=\"example.com\" via=- path=\"\" query=[] keep=true | Eof";
      web_v = "GET \"//x\" host-of=\"example.com\" host?=\"example.com\" path=[\"x\"] query=[] via?=- via*=[] => 200 cl=2 \"ok\"";
      rel = [ Path_differs ("", "/x") ] };
    { name = "%2F inside a segment"; raw = "GET /a%2Fb HTTP/1.1\r\nHost: example.com\r\n\r\n"; raises = false;
      cohttp_v = "Ok GET \"/a%2Fb\" HTTP/1.1 host=\"example.com\" via=- path=\"/a/b\" query=[] keep=true | Eof";
      web_v = " => 400 cl=11 close \"bad request\"";
      rel = [ Web_refuses 400 ] };
    { name = "..%2F.."; raw = "GET /..%2F.. HTTP/1.1\r\nHost: example.com\r\n\r\n"; raises = false;
      cohttp_v = "Ok GET \"/..%2F..\" HTTP/1.1 host=\"example.com\" via=- path=\"/../..\" query=[] keep=true | Eof";
      web_v = " => 400 cl=11 close \"bad request\"";
      rel = [ Web_refuses 400 ] };
    { name = "OPTIONS *"; raw = "OPTIONS * HTTP/1.1\r\nHost: example.com\r\n\r\n"; raises = false;
      cohttp_v = "Ok OPTIONS \"*\" HTTP/1.1 host=\"example.com\" via=- path=\"*\" query=[] keep=true | Eof";
      web_v = "OPTIONS \"*\" host-of=\"example.com\" host?=\"example.com\" path=[] query=[] via?=- via*=[] => 200 cl=2 \"ok\"";
      rel = [ Path_differs ("*", "/") ] };
    { name = "obs-fold"; raw = "GET /about HTTP/1.1\r\nHost: example.com\r\nvia: a\r\n b\r\n\r\n"; raises = false;
      cohttp_v = "Eof";
      web_v = " => 400 cl=11 close \"bad request\"";
      rel = [ Both_refuse 400 ] };
    { name = "HTTP/1.0 without Host"; raw = "GET /about HTTP/1.0\r\n\r\n"; raises = false;
      cohttp_v = "Ok GET \"/about\" HTTP/1.0 host=- via=- path=\"/about\" query=[] keep=false | closed";
      web_v = "GET \"/about\" host-of=\"\" host?=- path=[\"about\"] query=[] via?=- via*=[] => 200 cl=2 close \"ok\"";
      rel = [ Equal ] };
    { name = "Host upper case with a port"; raw = "GET /about HTTP/1.1\r\nHost: Example.COM:80\r\n\r\n"; raises = false;
      cohttp_v = "Ok GET \"/about\" HTTP/1.1 host=\"Example.COM:80\" via=- path=\"/about\" query=[] keep=true | Eof";
      web_v = "GET \"/about\" host-of=\"example.com\" host?=\"example.com\" path=[\"about\"] query=[] via?=- via*=[] => 200 cl=2 \"ok\"";
      rel = [ Host_normalised "example.com" ] };
    { name = "%2e%2e segment"; raw = "GET /%2e%2e/x HTTP/1.1\r\nHost: example.com\r\n\r\n"; raises = false;
      cohttp_v = "Ok GET \"/%2e%2e/x\" HTTP/1.1 host=\"example.com\" via=- path=\"/../x\" query=[] keep=true | Eof";
      web_v = " => 400 cl=11 close \"bad request\"";
      rel = [ Web_refuses 400 ] };
    { name = "Host: ."; raw = "GET /about HTTP/1.1\r\nHost: .\r\n\r\n"; raises = false;
      cohttp_v = "Ok GET \"/about\" HTTP/1.1 host=\".\" via=- path=\"/about\" query=[] keep=true | Eof";
      web_v = " => 400 cl=11 close \"bad request\"";
      rel = [ Web_refuses 400 ] };
    { name = "Host: .."; raw = "GET /about HTTP/1.1\r\nHost: ..\r\n\r\n"; raises = false;
      cohttp_v = "Ok GET \"/about\" HTTP/1.1 host=\"..\" via=- path=\"/about\" query=[] keep=true | Eof";
      web_v = " => 400 cl=11 close \"bad request\"";
      rel = [ Web_refuses 400 ] };
    { name = "Host: ..."; raw = "GET /about HTTP/1.1\r\nHost: ...\r\n\r\n"; raises = false;
      cohttp_v = "Ok GET \"/about\" HTTP/1.1 host=\"...\" via=- path=\"/about\" query=[] keep=true | Eof";
      web_v = " => 400 cl=11 close \"bad request\"";
      rel = [ Web_refuses 400 ] };
    { name = "Host: a..b"; raw = "GET /about HTTP/1.1\r\nHost: a..b\r\n\r\n"; raises = false;
      cohttp_v = "Ok GET \"/about\" HTTP/1.1 host=\"a..b\" via=- path=\"/about\" query=[] keep=true | Eof";
      web_v = " => 400 cl=11 close \"bad request\"";
      rel = [ Web_refuses 400 ] };
    { name = "Host: .git"; raw = "GET /about HTTP/1.1\r\nHost: .git\r\n\r\n"; raises = false;
      cohttp_v = "Ok GET \"/about\" HTTP/1.1 host=\".git\" via=- path=\"/about\" query=[] keep=true | Eof";
      web_v = " => 400 cl=11 close \"bad request\"";
      rel = [ Web_refuses 400 ] };
    { name = "Host: a.."; raw = "GET /about HTTP/1.1\r\nHost: a..\r\n\r\n"; raises = false;
      cohttp_v = "Ok GET \"/about\" HTTP/1.1 host=\"a..\" via=- path=\"/about\" query=[] keep=true | Eof";
      web_v = " => 400 cl=11 close \"bad request\"";
      rel = [ Web_refuses 400 ] };
    { name = "Host: [.]"; raw = "GET /about HTTP/1.1\r\nHost: [.]\r\n\r\n"; raises = false;
      cohttp_v = "Ok GET \"/about\" HTTP/1.1 host=\"[.]\" via=- path=\"/about\" query=[] keep=true | Eof";
      web_v = " => 400 cl=11 close \"bad request\"";
      rel = [ Web_refuses 400 ] };
    { name = "Host: [..]"; raw = "GET /about HTTP/1.1\r\nHost: [..]\r\n\r\n"; raises = false;
      cohttp_v = "Ok GET \"/about\" HTTP/1.1 host=\"[..]\" via=- path=\"/about\" query=[] keep=true | Eof";
      web_v = " => 400 cl=11 close \"bad request\"";
      rel = [ Web_refuses 400 ] };
    { name = "Host: [::1]"; raw = "GET /about HTTP/1.1\r\nHost: [::1]\r\n\r\n"; raises = false;
      cohttp_v = "Ok GET \"/about\" HTTP/1.1 host=\"[::1]\" via=- path=\"/about\" query=[] keep=true | Eof";
      web_v = "GET \"/about\" host-of=\"::1\" host?=\"::1\" path=[\"about\"] query=[] via?=- via*=[] => 200 cl=2 \"ok\"";
      rel = [ Host_normalised "::1" ] };
    { name = "Host: [::1]:8080"; raw = "GET /about HTTP/1.1\r\nHost: [::1]:8080\r\n\r\n"; raises = false;
      cohttp_v = "Ok GET \"/about\" HTTP/1.1 host=\"[::1]:8080\" via=- path=\"/about\" query=[] keep=true | Eof";
      web_v = "GET \"/about\" host-of=\"::1\" host?=\"::1\" path=[\"about\"] query=[] via?=- via*=[] => 200 cl=2 \"ok\"";
      rel = [ Host_normalised "::1" ] };
    { name = "Host: example.com:"; raw = "GET /about HTTP/1.1\r\nHost: example.com:\r\n\r\n"; raises = false;
      cohttp_v = "Ok GET \"/about\" HTTP/1.1 host=\"example.com:\" via=- path=\"/about\" query=[] keep=true | Eof";
      web_v = "GET \"/about\" host-of=\"example.com\" host?=\"example.com\" path=[\"about\"] query=[] via?=- via*=[] => 200 cl=2 \"ok\"";
      rel = [ Host_normalised "example.com" ] };
    { name = "Host: -x"; raw = "GET /about HTTP/1.1\r\nHost: -x\r\n\r\n"; raises = false;
      cohttp_v = "Ok GET \"/about\" HTTP/1.1 host=\"-x\" via=- path=\"/about\" query=[] keep=true | Eof";
      web_v = "GET \"/about\" host-of=\"-x\" host?=\"-x\" path=[\"about\"] query=[] via?=- via*=[] => 200 cl=2 \"ok\"";
      rel = [ Equal ] };
    { name = "a body over 1 MiB"; raw = big_body; raises = false;
      cohttp_v = "Ok POST \"/f\" HTTP/1.1 host=\"example.com\" via=- path=\"/f\" query=[] keep=true body=<1048577 bytes> | Eof";
      web_v = " => 413 cl=17 close \"payload too large\"";
      rel = [ Web_refuses 413 ] };
    { name = "a head over 64 KiB"; raw = big_head; raises = false;
      cohttp_v = "Ok GET \"/about\" HTTP/1.1 host=\"example.com\" via=- path=\"/about\" query=[] keep=true | Eof";
      web_v = " => 431 cl=0 close \"\"";
      rel = [ Web_refuses 431 ] };
    { name = "Host: example.com:abc"; raw = "GET /about HTTP/1.1\r\nHost: example.com:abc\r\n\r\n"; raises = false;
      cohttp_v = "Ok GET \"/about\" HTTP/1.1 host=\"example.com:abc\" via=- path=\"/about\" query=[] keep=true | Eof";
      web_v = " => 400 cl=11 close \"bad request\"";
      rel = [ Web_refuses 400 ] };
    { name = "Host: [::1"; raw = "GET /about HTTP/1.1\r\nHost: [::1\r\n\r\n"; raises = false;
      cohttp_v = "Ok GET \"/about\" HTTP/1.1 host=\"[::1\" via=- path=\"/about\" query=[] keep=true | Eof";
      web_v = " => 400 cl=11 close \"bad request\"";
      rel = [ Web_refuses 400 ] };
    { name = "Host: a b"; raw = "GET /about HTTP/1.1\r\nHost: a b\r\n\r\n"; raises = false;
      cohttp_v = "Ok GET \"/about\" HTTP/1.1 host=\"a b\" via=- path=\"/about\" query=[] keep=true | Eof";
      web_v = " => 400 cl=11 close \"bad request\"";
      rel = [ Web_refuses 400 ] };
    { name = "a target byte >= 0x80"; raw = "GET /caf\195\169 HTTP/1.1\r\nHost: example.com\r\n\r\n"; raises = false;
      cohttp_v = "Ok GET \"/caf\\195\\169\" HTTP/1.1 host=\"example.com\" via=- path=\"/caf\\195\\169\" query=[] keep=true | Eof";
      web_v = "GET \"/caf\\195\\169\" host-of=\"example.com\" host?=\"example.com\" path=[\"caf\\195\\169\"] query=[] via?=- via*=[] => 200 cl=2 \"ok\"";
      rel = [ Equal ] };
    { name = "# in the target"; raw = "GET /a#frag HTTP/1.1\r\nHost: example.com\r\n\r\n"; raises = false;
      cohttp_v = "Ok GET \"/a#frag\" HTTP/1.1 host=\"example.com\" via=- path=\"/a\" query=[] keep=true | Eof";
      web_v = "GET \"/a#frag\" host-of=\"example.com\" host?=\"example.com\" path=[\"a#frag\"] query=[] via?=- via*=[] => 200 cl=2 \"ok\"";
      rel = [ Path_differs ("/a", "/a#frag") ] };
    { name = "a handler that raises"; raw = "GET /about HTTP/1.1\r\nHost: example.com\r\n\r\n"; raises = true;
      cohttp_v = "Ok GET \"/about\" HTTP/1.1 host=\"example.com\" via=- path=\"/about\" query=[] keep=true | Eof";
      web_v = "GET \"/about\" host-of=\"example.com\" host?=\"example.com\" path=[\"about\"] query=[] via?=- via*=[] => 500 cl=0 \"\"";
      rel = [ Equal ] };
    { name = "HTTP/1.0 keep-alive, twice"; raw = "GET /about HTTP/1.0\r\nHost: example.com\r\nConnection: keep-alive\r\n\r\nGET /about HTTP/1.0\r\nHost: example.com\r\nConnection: keep-alive\r\n\r\n"; raises = false;
      cohttp_v = "Ok GET \"/about\" HTTP/1.0 host=\"example.com\" via=- path=\"/about\" query=[] keep=true | Ok GET \"/about\" HTTP/1.0 host=\"example.com\" via=- path=\"/about\" query=[] keep=true | Eof";
      web_v = "GET \"/about\" host-of=\"example.com\" host?=\"example.com\" path=[\"about\"] query=[] via?=- via*=[] => 200 cl=2 close \"ok\"";
      rel = [ Keep_alive_differs (true, false); Requests_differ (2, 1) ] };
    { name = "Content-Length and Transfer-Encoding"; raw = "POST /f HTTP/1.1\r\nHost: example.com\r\nContent-Length: 3\r\nTransfer-Encoding: chunked\r\n\r\n3\r\nabc\r\n0\r\n\r\n"; raises = false;
      cohttp_v = "Ok POST \"/f\" HTTP/1.1 host=\"example.com\" via=- path=\"/f\" query=[] keep=true body=\"abc\" | Eof";
      web_v = " => 400 cl=11 close \"bad request\"";
      rel = [ Web_refuses 400 ] };
    { name = "two Content-Length"; raw = "POST /f HTTP/1.1\r\nHost: example.com\r\nContent-Length: 3\r\nContent-Length: 3\r\n\r\nabc"; raises = false;
      cohttp_v = "Ok POST \"/f\" HTTP/1.1 host=\"example.com\" via=- path=\"/f\" query=[] keep=true body=\"abc\" | Eof";
      web_v = " => 400 cl=11 close \"bad request\"";
      rel = [ Web_refuses 400 ] };
    { name = "bare LF line ends"; raw = "GET /about HTTP/1.1\nHost: example.com\n\n"; raises = false;
      cohttp_v = "Invalid \"Could not match: \\\"\\\\r\\\\n\\\"\"";
      web_v = " => 400 cl=11 close \"bad request\"";
      rel = [ Both_refuse 400 ] };
    { name = "Host : (a space before the colon)"; raw = "GET /about HTTP/1.1\r\nHost : example.com\r\n\r\n"; raises = false;
      cohttp_v = "Invalid \"Invalid Header Key\"";
      web_v = " => 400 cl=11 close \"bad request\"";
      rel = [ Both_refuse 400 ] };
    { name = "POST chunked"; raw = "POST /f HTTP/1.1\r\nHost: example.com\r\nTransfer-Encoding: chunked\r\n\r\n3\r\nabc\r\n0\r\n\r\n"; raises = false;
      cohttp_v = "Ok POST \"/f\" HTTP/1.1 host=\"example.com\" via=- path=\"/f\" query=[] keep=true body=\"abc\" | Eof";
      web_v = "POST \"/f\" host-of=\"example.com\" host?=\"example.com\" path=[\"f\"] query=[] via?=- via*=[] body=\"abc\" => 200 cl=2 \"ok\"";
      rel = [ Equal ] };
    { name = "HEAD"; raw = "HEAD /about HTTP/1.1\r\nHost: example.com\r\n\r\n"; raises = false;
      cohttp_v = "Ok HEAD \"/about\" HTTP/1.1 host=\"example.com\" via=- path=\"/about\" query=[] keep=true | Eof";
      web_v = "HEAD \"/about\" host-of=\"example.com\" host?=\"example.com\" path=[\"about\"] query=[] via?=- via*=[] => 200 cl=2 \"\"";
      rel = [ Equal ] };
    { name = "Expect: 100-continue"; raw = "POST /f HTTP/1.1\r\nHost: example.com\r\nExpect: 100-continue\r\nContent-Length: 3\r\n\r\nabc"; raises = false;
      cohttp_v = "Ok POST \"/f\" HTTP/1.1 host=\"example.com\" via=- path=\"/f\" query=[] keep=true body=\"abc\" | Eof";
      web_v = "POST \"/f\" host-of=\"example.com\" host?=\"example.com\" path=[\"f\"] query=[] via?=- via*=[] body=\"abc\" => 200 cl=2 \"ok\"";
      rel = [ Equal ] };
    { name = "two GETs pipelined"; raw = "GET /a HTTP/1.1\r\nHost: example.com\r\n\r\nGET /b HTTP/1.1\r\nHost: example.com\r\n\r\n"; raises = false;
      cohttp_v = "Ok GET \"/a\" HTTP/1.1 host=\"example.com\" via=- path=\"/a\" query=[] keep=true | Ok GET \"/b\" HTTP/1.1 host=\"example.com\" via=- path=\"/b\" query=[] keep=true | Eof";
      web_v = "GET \"/a\" host-of=\"example.com\" host?=\"example.com\" path=[\"a\"] query=[] via?=- via*=[] | GET \"/b\" host-of=\"example.com\" host?=\"example.com\" path=[\"b\"] query=[] via?=- via*=[] => 200 cl=2 \"ok\" | 200 cl=2 \"ok\"";
      rel = [ Equal ] };
    { name = "a GET with a body, then a GET"; raw = "GET /about HTTP/1.1\r\nHost: example.com\r\nContent-Length: 39\r\n\r\nGET /admin HTTP/1.1\r\nHost: example.com\r\n\r\n"; raises = false;
      cohttp_v = "Ok GET \"/about\" HTTP/1.1 host=\"example.com\" via=- path=\"/about\" query=[] keep=true | Ok GET \"/admin\" HTTP/1.1 host=\"example.com\" via=- path=\"/admin\" query=[] keep=true | Eof";
      web_v = " => 400 cl=11 close \"bad request\"";
      rel = [ Web_refuses 400; Requests_differ (2, 0) ] };
  ]

(* OBSERVED: the Web status of a cell whose two axes refuse with different statuses (none in this grid: every axis
   refusal is a 400). A missing entry fails the cell and prints the status the Web server returned for it *)
let conflict_cells : (string option * string * int) list = []

(* a grid cell's relation from its axes. A refusal on either axis makes the cell one: [Both_refuse] if cohttp refused
   on either axis, [Web_refuses] otherwise, with the status of the refusing axis; statuses are never merged, so when
   both axes refuse with different statuses the cell's status is its [conflict_cells] entry. Otherwise the cell is
   the union of its axes' differences, or [Equal] when there are none. [None]: a conflict with no entry *)
let combine h t hr rr =
  let web_status l = List.find_map (function Web_refuses s | Both_refuse s -> Some s | _ -> None) l in
  let cohttp_refuses l = List.exists (function Both_refuse _ | Cohttp_refuses -> true | _ -> false) l in
  let c = cohttp_refuses hr || cohttp_refuses rr in
  let refusal s = Some [ (if c then Both_refuse s else Web_refuses s) ] in
  match (web_status hr, web_status rr) with
  | Some a, Some b when a <> b -> (
      match List.find_opt (fun (h', t', _) -> h' = h && t' = t) conflict_cells with Some (_, _, s) -> refusal s | None -> None)
  | Some s, _ | None, Some s -> refusal s
  | None, None when c -> Some [ Cohttp_refuses ]
  | None, None -> ( match List.sort_uniq compare (List.filter (fun x -> x <> Equal) (hr @ rr)) with [] -> Some [ Equal ] | l -> Some l)

let init () =
  Run.register "web-diff: the host axis (GET /about)" (fun () ->
    Eio_main.run @@ fun _ ->
    let got = List.map (fun h -> let raw = req ~host:h "/about" in let c = cohttp raw and w = web raw in (h, show_c c, show_w w, relate c w)) hosts in
    if got <> host_rows then
      failwith
        (String.concat "\n" @@ "observed (as OCaml rows):" ::
           (List.map (fun (h, c, w, r) -> Printf.sprintf "    (%s,\n     %S,\n     %S,\n     %s);" (match h with Some h -> Printf.sprintf "Some %S" h | None -> "None") c w (ml_rels r)) got)));
  Run.register "web-diff: the resource axis (Host: example.com)" (fun () ->
    Eio_main.run @@ fun _ ->
    let got = List.map (fun t -> let raw = req t in let c = cohttp raw and w = web raw in (t, show_c c, show_w w, relate c w)) resources in
    if got <> resource_rows then
      failwith
        (String.concat "\n" @@ "observed (as OCaml rows):" :: (List.map (fun (t, c, w, r) -> Printf.sprintf "    (%S,\n     %S,\n     %S,\n     %s);" t c w (ml_rels r)) got)));
  Run.register "web-diff: every host x resource cell relates as its axes say" (fun () ->
    Eio_main.run @@ fun _ ->
    let bad = ref [] in
    List.iter
      (fun h ->
        List.iter
          (fun t ->
            let raw = req ~host:h t in
            let w = web raw in
            let got = relate (cohttp raw) w in
            let hr = match List.find_opt (fun (h', _, _, _) -> h' = h) host_rows with Some (_, _, _, r) -> r | None -> [] in
            let rr = match List.find_opt (fun (t', _, _, _) -> t' = t) resource_rows with Some (_, _, _, r) -> r | None -> [] in
            match combine h t hr rr with
            | None ->
                bad := Printf.sprintf "%s %S: the axes refuse with different statuses; observed %s (add it to conflict_cells)" (host_name h) t (show_w w) :: !bad
            | Some want -> if got <> want then bad := Printf.sprintf "%s %S: %s, expected %s" (host_name h) t (show_rels got) (show_rels want) :: !bad)
          resources)
      hosts;
    Run.eq ~show:string_of_int (List.length hosts * List.length resources) 344;
    if !bad <> [] then failwith (String.concat "\n" (List.rev !bad)));
  Run.register "web-diff: the edge cases, the host gate and the framing cases" (fun () ->
    Eio_main.run @@ fun _ ->
    (match List.filter_map check_row extra_rows with [] -> () | l -> failwith (String.concat "\n" ("observed (as OCaml rows):" :: l)));
    Run.eq ~show:string_of_int (List.length extra_rows) 46)
