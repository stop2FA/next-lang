(* Route_core's pattern, Route_ui's kinds, request, decode and settle, Nl_rt_web's arm and dispatch, and
   the route pass (Route_check). Nothing connects: dispatch is called in process on parsed requests, and the
   HEAD case goes through serve_flow over a socketpair. *)

module Rc = Nl_rt.Route_core
module Ru = Nl_rt.Route_ui
module W = Nl_rt_web

let show = String.concat ","
let showp l = "[" ^ String.concat "; " (List.map (fun (k, v) -> Printf.sprintf "%S=%S" k v) l) ^ "]"

let show_segs = function
  | Ok segs -> "[" ^ String.concat " " (List.map (function Rc.Lit l -> l | Rc.Param p -> ":" ^ p) segs) ^ "]"
  | Error e -> "Error " ^ e

let check_segs = function
  | Ok segs -> "[" ^ String.concat " " (List.map (function Nl.Route_check.Lit l -> l | Nl.Route_check.Param p -> ":" ^ p) segs) ^ "]"
  | Error e -> "Error " ^ e

(* a hand-written params codec over Route_core, as the deriver writes one: [(name, wire, field)] and a record of strings *)
type q = { name : string; tags : string list; n : int; blob : string }

let fields =
  [ Rc.field "name" "name" Rc.text_param; Rc.list_field "tags" "t" Rc.text_param; Rc.field "n" "n" Rc.int_param; Rc.json_field "blob" "blob" ]

let codec ?(fs = fields) () : q Rc.params =
  Rc.make fs
    (fun v -> List.filter (fun (w, _) -> List.exists (fun (f : Rc.field) -> f.wire = w) fs) [ ("name", [ v.name ]); ("t", v.tags); ("n", [ string_of_int v.n ]); ("blob", [ v.blob ]) ])
    (fun get ->
      let ( let* ) = Result.bind in
      let has w = List.exists (fun (f : Rc.field) -> f.wire = w) fs in
      let* name = if has "name" then Rc.one Rc.text_param "name" (get "name") else Ok "" in
      let* tags = if has "t" then Rc.many Rc.text_param "t" (get "t") else Ok [] in
      let* n = if has "n" then Rc.one Rc.int_param "n" (get "n") else Ok 0 in
      let* blob = if has "blob" then Nl_rt.Route.one_json (fun j -> Ok (Yojson.Safe.to_string j)) "blob" (get "blob") else Ok "" in
      Ok { name; tags; n; blob })

(* the reply: an int, written as a JSON number *)
let enc n = Nl_rt.Json_write.int n
let dec (j : Yojson.Safe.t) = match j with `Int n -> Ok n | _ -> Error (`Json_error "expected int")
let route ?fs m pattern = Nl_rt.Route.make m pattern (codec ?fs ()) enc dec
let q0 = { name = "a b/ü"; tags = [ "x"; "y&z" ]; n = 7; blob = "[1,2]" }

let req_text (r : Nl_rt.Ui.request) =
  Nl_rt.Ui.meth_name r.meth ^ " " ^ r.url ^ String.concat "" (List.map (fun (k, v) -> "\n" ^ k ^ ": " ^ v) r.headers)
  ^ match r.body with Some b -> "\n\n" ^ b | None -> ""

let request ?(meth = W.Get) ?(headers = [ ("Host", "h") ]) ?(body = "") target =
  match W.parse_request ~meth ~target ~http11:true ~headers ~body with Some r -> r | None -> failwith ("unparsed " ^ target)

(* status, Allow, body *)
let answer h r =
  let resp = h r in
  (W.status_of resp, Option.value (List.assoc_opt "Allow" (W.headers_of resp)) ~default:"-", W.response_body_of resp)

let show_answer (s, a, b) = Printf.sprintf "%d allow=%s %s" s a b
let err code text = Rc.error_json code text

let init () =
  Run.register "route: pattern parse table, and the compiler's copy agrees" (fun () ->
    let table =
      [ ("/", "[]"); ("/todos", "[todos]"); ("/todos/:id/done", "[todos :id done]"); ("/a-b.c_d~e/:x-1", "[a-b.c_d~e :x-1]");
        ("", "Error the pattern is empty"); ("todos", "Error a pattern starts with /");
        ("/todos/", "Error a pattern has no empty segment (// or a trailing /)"); ("//x", "Error a pattern has no empty segment (// or a trailing /)");
        ("/a/:id/:id", "Error `:id` appears twice"); ("/a/:", "Error `:` is not a parameter: write :name (a-z, 0-9, -)");
        ("/a/:Id", "Error `:Id` is not a parameter: write :name (a-z, 0-9, -)"); ("/a/:1x", "Error `:1x` is not a parameter: write :name (a-z, 0-9, -)");
        ("/a b", "Error segment `a b` has a byte outside a-z A-Z 0-9 - . _ ~"); ("/a?x=1", "Error segment `a?x=1` has a byte outside a-z A-Z 0-9 - . _ ~");
        ("/x/%20", "Error segment `%20` has a byte outside a-z A-Z 0-9 - . _ ~"); ("/x/..", "Error a pattern segment is never . or ..");
        ("/x/.", "Error a pattern segment is never . or .."); ("/a:b", "Error segment `a:b` has a byte outside a-z A-Z 0-9 - . _ ~") ]
    in
    List.iter
      (fun (p, want) ->
        Run.eq ~show:Fun.id (show_segs (Rc.parse_pattern p)) want;
        Run.eq ~show:Fun.id (check_segs (Nl.Route_check.parse_pattern p)) want)
      table;
    (* a long segment is clipped in the message *)
    let long = "/" ^ String.make 40 '!' in
    Run.eq ~show:Fun.id (check_segs (Nl.Route_check.parse_pattern long)) (show_segs (Rc.parse_pattern long)));
  Run.register "route: make decides each field's kind by the pattern and the method" (fun () ->
    let kinds m p = match Ru.kinds_of m (Result.get_ok (Rc.parse_pattern p)) fields with Ok ks -> show (List.map (fun ((f : Rc.field), k) -> f.name ^ "=" ^ (match k with Ru.Path -> "path" | Ru.Query -> "query" | Ru.Body -> "body")) ks) | Error e -> e in
    let scalars = [ Rc.field "name" "name" Rc.text_param; Rc.list_field "tags" "t" Rc.text_param; Rc.field "n" "n" Rc.int_param ] in
    let kinds_s m p = match Ru.kinds_of m (Result.get_ok (Rc.parse_pattern p)) scalars with Ok ks -> show (List.map (fun ((f : Rc.field), k) -> f.name ^ "=" ^ (match k with Ru.Path -> "path" | Ru.Query -> "query" | Ru.Body -> "body")) ks) | Error e -> e in
    Run.eq ~show:Fun.id (kinds_s Nl_rt.Ui.Get "/x/:n") "name=query,tags=query,n=path";
    Run.eq ~show:Fun.id (kinds_s Nl_rt.Ui.Delete "/x") "name=query,tags=query,n=query";
    Run.eq ~show:Fun.id (kinds Nl_rt.Ui.Post "/x/:name") "name=path,tags=body,n=body,blob=body";
    Run.eq ~show:Fun.id (kinds Nl_rt.Ui.Patch "/x") "name=body,tags=body,n=body,blob=body";
    Run.eq ~show:Fun.id (kinds Nl_rt.Ui.Get "/x") "field blob is a JSON body value: a GET, HEAD or DELETE route takes path and query values only";
    Run.eq ~show:Fun.id (kinds Nl_rt.Ui.Post "/x/:blob") "field blob is in the path: a segment is one int, bool, text, date or enum value";
    Run.eq ~show:Fun.id (kinds Nl_rt.Ui.Post "/x/:tags") "field tags is in the path: a segment is one int, bool, text, date or enum value";
    Run.eq ~show:Fun.id (kinds Nl_rt.Ui.Post "/x/:nope") "`:nope` names no field of the params");
  Run.register "route: fetch builds the request: method, encoded path, query order, JSON body" (fun () ->
    let scalars = [ Rc.field "name" "name" Rc.text_param; Rc.list_field "tags" "t" Rc.text_param; Rc.field "n" "n" Rc.int_param ] in
    let r = route ~fs:scalars Nl_rt.Ui.Get "/files/:name" in
    Run.eq ~show:Fun.id (req_text (Ru.request r q0)) "GET /files/a%20b%2F%C3%BC?t=x&t=y%26z&n=7";
    let r = route ~fs:scalars Nl_rt.Ui.Delete "/x" in
    Run.eq ~show:Fun.id (req_text (Ru.request r { q0 with tags = [] })) "DELETE /x?name=a%20b%2F%C3%BC&n=7";
    let r = route Nl_rt.Ui.Post "/x/:n" in
    Run.eq ~show:Fun.id (req_text (Ru.request r q0))
      "POST /x/7\nContent-Type: application/json\n\n{\"name\":\"a b/ü\",\"t\":[\"x\",\"y&z\"],\"blob\":[1,2]}";
    let r = route ~fs:[ Rc.field "n" "n" Rc.int_param ] Nl_rt.Ui.Put "/x/:n" in
    Run.eq ~show:Fun.id (req_text (Ru.request r q0)) "PUT /x/7\nContent-Type: application/json\n\n{}");
  (* fetch still encodes a / in a path param as %2F; the server refuses the decoded / with its plain 400,
     which the client reads as Decode "status 400", not Bad_params *)
  Run.register "route: a path param holding / is refused by the server: a plain 400 the client reads as Decode" (fun () ->
    let scalars = [ Rc.field "name" "name" Rc.text_param; Rc.list_field "tags" "t" Rc.text_param; Rc.field "n" "n" Rc.int_param ] in
    let r = route ~fs:scalars Nl_rt.Ui.Get "/files/:name" in
    let target = "/files/a%20b%2F%C3%BC" in
    Run.eq ~show:Fun.id (Ru.request r { q0 with tags = []; n = 7 }).Nl_rt.Ui.url (target ^ "?n=7");
    Run.eq (W.parse_request ~meth:W.Get ~target ~http11:true ~headers:[ ("Host", "h") ] ~body:"" = None) true;
    let show_res = function
      | Ok n -> "Ok " ^ string_of_int n
      | Error (Ru.Bad_params m) -> "Bad_params " ^ m
      | Error Ru.No_route -> "No_route"
      | Error Ru.Method_not_allowed -> "Method_not_allowed"
      | Error Ru.Server_error -> "Server_error"
      | Error (Ru.Decode m) -> "Decode " ^ m
    in
    Run.eq ~show:Fun.id (show_res (Ru.of_response r (Nl_rt.Ui.make_response 400 [] "bad request"))) "Decode status 400");
  Run.register "route: decode reads every reply and the five failure shapes" (fun () ->
    let r = route Nl_rt.Ui.Post "/x" in
    let show_res = function
      | Ok n -> "Ok " ^ string_of_int n
      | Error (Ru.Bad_params m) -> "Bad_params " ^ m
      | Error Ru.No_route -> "No_route"
      | Error Ru.Method_not_allowed -> "Method_not_allowed"
      | Error Ru.Server_error -> "Server_error"
      | Error (Ru.Decode m) -> "Decode " ^ m
    in
    let d t = show_res (Ru.decode r t) in
    Run.eq ~show:Fun.id (d "42") "Ok 42";
    Run.eq ~show:Fun.id (d (err Rc.Bad_params "id: expected int")) "Bad_params id: expected int";
    Run.eq ~show:Fun.id (d (err Rc.Unsupported_media "expected Content-Type: application/json")) "Bad_params expected Content-Type: application/json";
    Run.eq ~show:Fun.id (d (err Rc.No_route "no route")) "No_route";
    Run.eq ~show:Fun.id (d (err Rc.Method_not_allowed "method not allowed")) "Method_not_allowed";
    Run.eq ~show:Fun.id (d (err Rc.Server_error "x")) "Server_error";
    Run.eq ~show:Fun.id (d "\"x\"") "Decode expected int";
    Run.eq ~show:Fun.id (d "<html>") "Decode the reply is not JSON";
    Run.eq ~show:Fun.id (d "[1e400]") "Decode the reply is not JSON";
    (* by the status *)
    let o s b = show_res (Ru.of_response r (Nl_rt.Ui.make_response s [] b)) in
    Run.eq ~show:Fun.id (o 200 "5") "Ok 5";
    Run.eq ~show:Fun.id (o 200 (err Rc.No_route "no route")) "Decode expected int";
    Run.eq ~show:Fun.id (o 405 (err Rc.Method_not_allowed "method not allowed")) "Method_not_allowed";
    Run.eq ~show:Fun.id (o 500 "") "Server_error";
    Run.eq ~show:Fun.id (o 502 "<html>") "Server_error";
    Run.eq ~show:Fun.id (o 404 "not found") "Decode status 404";
    (* settle: the decoded result is Ready; Refused stays Failed *)
    let slot = Nl_rt.Ui.Loading (1, None) in
    (match Ru.settle r slot 1 (Nl_rt.Outcome.Done (Nl_rt.Ui.make_response 200 [] "9")) with
     | Nl_rt.Ui.Ready (1, Ok 9) -> ()
     | _ -> failwith "settle 200");
    (match Ru.settle r slot 1 (Nl_rt.Outcome.Done (Nl_rt.Ui.make_response 400 [] (err Rc.Bad_params "n: missing"))) with
     | Nl_rt.Ui.Ready (1, Error (Ru.Bad_params "n: missing")) -> ()
     | _ -> failwith "settle 400");
    match Ru.settle r slot 1 (Nl_rt.Outcome.Refused Nl_rt.Ui.Offline) with Nl_rt.Ui.Failed (1, Nl_rt.Ui.Offline, None) -> () | _ -> failwith "settle refused");
  Run.register "route: dispatch matches literal before parameter, 404, 405 with Allow, 415, 400" (fun () ->
    let one = [ Rc.field "id" "id" Rc.text_param ] in
    let mk m p f = W.arm (Nl_rt.Route.make m p (Rc.make one (fun _ -> []) (fun get -> Rc.one Rc.text_param "id" (get "id"))) enc dec) f in
    let none = Rc.make [] (fun _ -> []) (fun _ -> Ok ()) in
    let arms =
      [ mk Nl_rt.Ui.Get "/todos/:id" (fun _ _ -> 1);
        W.arm (Nl_rt.Route.make Nl_rt.Ui.Get "/todos/new" none enc dec) (fun _ () -> 2);
        mk Nl_rt.Ui.Post "/todos/:id" (fun _ _ -> 3);
        W.arm (Nl_rt.Route.make Nl_rt.Ui.Delete "/todos" none enc dec) (fun _ () -> 4) ]
    in
    let h = match W.dispatch arms with Ok h -> h | Error _ -> failwith "conflict" in
    let a ?meth ?headers ?body t = show_answer (answer h (request ?meth ?headers ?body t)) in
    Run.eq ~show:Fun.id (a "/todos/new") "200 allow=- 2";
    Run.eq ~show:Fun.id (a "/todos/x") "200 allow=- 1";
    Run.eq ~show:Fun.id (a "/todos/x/y") ("404 allow=- " ^ err Rc.No_route "no route");
    Run.eq ~show:Fun.id (a "/") ("404 allow=- " ^ err Rc.No_route "no route");
    Run.eq ~show:Fun.id (a ~meth:W.Put "/todos/x") ("405 allow=GET, HEAD, POST " ^ err Rc.Method_not_allowed "method not allowed");
    Run.eq ~show:Fun.id (a ~meth:W.Get "/todos") ("405 allow=DELETE " ^ err Rc.Method_not_allowed "method not allowed");
    Run.eq ~show:Fun.id (a ~meth:W.Options "/todos") ("405 allow=DELETE " ^ err Rc.Method_not_allowed "method not allowed");
    Run.eq ~show:Fun.id (a ~meth:(W.Other "TRACE") "/todos/x") ("405 allow=GET, HEAD, POST " ^ err Rc.Method_not_allowed "method not allowed");
    (* a body route: the literal /todos/new has no POST arm, so the parameter arm takes it *)
    let json = [ ("Host", "h"); ("Content-Type", "application/json; charset=utf-8") ] in
    Run.eq ~show:Fun.id (a ~meth:W.Post ~headers:json ~body:"{}" "/todos/new") "200 allow=- 3";
    Run.eq ~show:Fun.id (a ~meth:W.Post ~headers:[ ("Host", "h"); ("Content-Type", "text/plain") ] ~body:"{}" "/todos/x")
      ("415 allow=- " ^ err Rc.Unsupported_media "expected Content-Type: application/json");
    Run.eq ~show:Fun.id (a ~meth:W.Post ~body:"{}" "/todos/x") ("415 allow=- " ^ err Rc.Unsupported_media "expected Content-Type: application/json");
    Run.eq ~show:Fun.id (a ~meth:W.Post ~headers:json ~body:"[1]" "/todos/x") ("400 allow=- " ^ err Rc.Bad_params "body: expected a JSON object");
    Run.eq ~show:Fun.id (a ~meth:W.Post ~headers:json ~body:"{" "/todos/x") ("400 allow=- " ^ err Rc.Bad_params "body: expected a JSON object");
    Run.eq ~show:Fun.id (a ~meth:W.Post ~headers:json ~body:"{\"id\":\"y\"}" "/todos/x") ("400 allow=- " ^ err Rc.Bad_params "id: in the path and the body"));
  Run.register "route: params from path, query and body; duplicates, path-in-query, list fields, JSON body fields" (fun () ->
    let scalars = [ Rc.field "name" "name" Rc.text_param; Rc.list_field "tags" "t" Rc.text_param; Rc.field "n" "n" Rc.int_param ] in
    let show_q v = Printf.sprintf "%s|%s|%d|%s" v.name (String.concat "+" v.tags) v.n v.blob in
    let get_h = match W.dispatch [ W.arm (route ~fs:scalars Nl_rt.Ui.Get "/q/:n") (fun _ v -> String.length (show_q v)) ] with Ok h -> h | Error _ -> failwith "c" in
    let seen = ref "" in
    let post_h = match W.dispatch [ W.arm (route Nl_rt.Ui.Post "/p/:n") (fun _ v -> seen := show_q v; 0) ] with Ok h -> h | Error _ -> failwith "c" in
    let a h ?meth ?headers ?body t = show_answer (answer h (request ?meth ?headers ?body t)) in
    Run.eq ~show:Fun.id (a get_h "/q/7?name=a+b&t=x&t=y") (Printf.sprintf "200 allow=- %d" (String.length "a b|x+y|7|"));
    Run.eq ~show:Fun.id (a get_h "/q/7?name=a&name=b") ("400 allow=- " ^ err Rc.Bad_params "name: repeated");
    Run.eq ~show:Fun.id (a get_h "/q/7") ("400 allow=- " ^ err Rc.Bad_params "name: missing");
    Run.eq ~show:Fun.id (a get_h "/q/7?name=a&n=8") ("400 allow=- " ^ err Rc.Bad_params "n: in the path and the query");
    Run.eq ~show:Fun.id (a get_h "/q/x?name=a") ("400 allow=- " ^ err Rc.Bad_params "n: expected int");
    Run.eq ~show:Fun.id (a get_h "/q/2147483648?name=a") ("400 allow=- " ^ err Rc.Bad_params "n: expected int");
    let json = [ ("Host", "h"); ("Content-Type", "application/json") ] in
    Run.eq ~show:Fun.id (a post_h ~meth:W.Post ~headers:json ~body:{|{"name":"a","t":["x","y"],"blob":{"k":[true,null]}}|} "/p/3") "200 allow=- 0";
    Run.eq ~show:Fun.id !seen {|a|x+y|3|{"k":[true,null]}|};
    let bad body m = Run.eq ~show:Fun.id (a post_h ~meth:W.Post ~headers:json ~body "/p/3") ("400 allow=- " ^ err Rc.Bad_params m) in
    bad {|{"name":1,"t":[],"blob":0}|} "name: expected text";
    bad {|{"name":"a","t":"x","blob":0}|} "t: expected text";
    bad {|{"name":"a","t":[1],"blob":0}|} "t: expected text";
    bad {|{"name":"a","t":[]}|} "blob: missing";
    bad {|{"name":"a","name":"b","t":[],"blob":0}|} "name: repeated";
    bad {|{"name":"a","t":[],"blob":0,"n":4}|} "n: in the path and the body";
    (* a POST route reads no query, but a path field in it is still refused *)
    Run.eq ~show:Fun.id (a post_h ~meth:W.Post ~headers:json ~body:{|{"name":"a","t":[],"blob":0}|} "/p/3?name=zz") "200 allow=- 0";
    Run.eq ~show:Fun.id !seen "a||3|0";
    Run.eq ~show:Fun.id (a post_h ~meth:W.Post ~headers:json ~body:{|{"name":"a","t":[],"blob":0}|} "/p/3?n=4") ("400 allow=- " ^ err Rc.Bad_params "n: in the path and the query"));
  Run.register "route: dispatch refuses two arms of one method with one shape" (fun () ->
    let none = Rc.make [ Rc.field "id" "id" Rc.int_param ] (fun _ -> []) (fun _ -> Ok ()) in
    let arm m p = W.arm (Nl_rt.Route.make m p none enc dec) (fun _ () -> 0) in
    (match W.dispatch [ arm Nl_rt.Ui.Get "/a/:id"; arm Nl_rt.Ui.Post "/a/:id"; arm Nl_rt.Ui.Get "/b/:id"; arm Nl_rt.Ui.Get "/a/new" ] with
     | Ok _ -> ()
     | Error (W.Same_shape (x, y)) -> failwith (x ^ " / " ^ y));
    (match W.dispatch [ arm Nl_rt.Ui.Get "/a"; arm Nl_rt.Ui.Post "/x/:id/y"; arm Nl_rt.Ui.Post "/x/:id/y" ] with
     | Error (W.Same_shape (x, y)) -> Run.eq (x, y) ("POST /x/:id/y", "POST /x/:id/y")
     | Ok _ -> failwith "no conflict");
    let other = Rc.make [ Rc.field "k" "k" Rc.int_param ] (fun _ -> []) (fun _ -> Ok ()) in
    match W.dispatch [ arm Nl_rt.Ui.Get "/a/:id"; W.arm (Nl_rt.Route.make Nl_rt.Ui.Get "/a/:k" other enc dec) (fun _ () -> 0) ] with
    | Error (W.Same_shape (x, y)) -> Run.eq (x, y) ("GET /a/:id", "GET /a/:k")
    | Ok _ -> failwith "no conflict");
  (* the conflict search is all pairs, not adjacent ones *)
  Run.register "route: dispatch finds a same-shape pair that is not adjacent" (fun () ->
    let one k = Rc.make [ Rc.field k k Rc.int_param ] (fun _ -> []) (fun _ -> Ok ()) in
    let none = Rc.make [] (fun _ -> []) (fun _ -> Ok ()) in
    match
      W.dispatch
        [ W.arm (Nl_rt.Route.make Nl_rt.Ui.Get "/a/:x" (one "x") enc dec) (fun _ () -> 0);
          W.arm (Nl_rt.Route.make Nl_rt.Ui.Post "/b" none enc dec) (fun _ () -> 0);
          W.arm (Nl_rt.Route.make Nl_rt.Ui.Get "/a/:y" (one "y") enc dec) (fun _ () -> 0) ]
    with
    | Error (W.Same_shape (x, y)) -> Run.eq (x, y) ("GET /a/:x", "GET /a/:y")
    | Ok _ -> failwith "no conflict");
  (* an empty Req.text path value builds "/users//posts"; the server drops the empty segment, so
     without the flag the shorter sibling "/users/:name" would serve it with name = "posts" *)
  Run.register "route: an empty path parameter is no-route, not a sibling arm" (fun () ->
    let name = Rc.make [ Rc.field "name" "name" Rc.text_param ] (fun v -> [ ("name", [ v ]) ]) (fun get -> Rc.one Rc.text_param "name" (get "name")) in
    let posts = Nl_rt.Route.make Nl_rt.Ui.Get "/users/:name/posts" name enc dec in
    let user = Nl_rt.Route.make Nl_rt.Ui.Get "/users/:name" name enc dec in
    let list = Nl_rt.Route.make Nl_rt.Ui.Get "/users" (Rc.make [] (fun _ -> []) (fun _ -> Ok ())) enc dec in
    let h =
      match W.dispatch [ W.arm posts (fun _ _ -> 1); W.arm user (fun _ n -> String.length n); W.arm list (fun _ () -> 3) ] with
      | Ok h -> h
      | Error _ -> failwith "conflict"
    in
    let url r v = (Ru.request r v).Nl_rt.Ui.url in
    Run.eq ~show:Fun.id (url posts "") "/users//posts";
    Run.eq ~show:Fun.id (url user "") "/users/";
    let a t = show_answer (answer h (request t)) in
    let no_route = "404 allow=- " ^ err Rc.No_route "no route" in
    Run.eq ~show:Fun.id (a (url posts "")) no_route;
    Run.eq ~show:Fun.id (a (url user "")) no_route;
    Run.eq ~show:Fun.id (a "/users/posts") "200 allow=- 5";
    Run.eq ~show:Fun.id (a (url posts "ann")) "200 allow=- 1";
    Run.eq ~show:Fun.id (a "/users") "200 allow=- 3";
    Run.eq ~show:Fun.id (a "/users?x=1") "200 allow=- 3";
    (* the flag: interior and trailing empty segments, never the root; plain handlers keep the dropped path *)
    let flag t = (request t).W.empty_segment in
    Run.eq (List.map flag [ "/"; "/a"; "/a/b"; "/a//b"; "/a/"; "//a"; "/?q=/"; "/a?q=//" ]) [ false; false; false; true; true; true; false; false ];
    Run.eq ~show (W.path_of (request "/a//b/")) [ "a"; "b" ]);
  Run.register "route: HEAD is served by the GET arm, its body dropped and Content-Length kept" (fun () ->
    let none = Rc.make [] (fun _ -> []) (fun _ -> Ok ()) in
    let h = match W.dispatch [ W.arm (Nl_rt.Route.make Nl_rt.Ui.Get "/n" none enc dec) (fun _ () -> 12345) ] with Ok h -> h | Error _ -> failwith "c" in
    let a, b = Unix.socketpair Unix.PF_UNIX Unix.SOCK_STREAM 0 in
    let out =
      Eio_main.run @@ fun _env ->
      Eio.Switch.run @@ fun sw ->
      let srv = Eio_unix.Net.import_socket_stream ~sw ~close_unix:true a in
      let cli = Eio_unix.Net.import_socket_stream ~sw ~close_unix:true b in
      let out = ref "" in
      Eio.Fiber.both
        (fun () ->
          W.serve_flow (srv :> Eio.Flow.source_ty Eio.Resource.t) (srv :> Eio.Flow.sink_ty Eio.Resource.t) h;
          try Eio.Flow.shutdown srv `All with Eio.Io _ -> ())
        (fun () ->
          Eio.Flow.copy_string "HEAD /n HTTP/1.1\r\nHost: h\r\n\r\nGET /n HTTP/1.1\r\nHost: h\r\n\r\n" cli;
          Eio.Flow.shutdown cli `Send;
          out := Eio.Buf_read.(parse_exn take_all) ~max_size:1_000_000 cli);
      !out
    in
    Run.eq ~show:Fun.id out
      "HTTP/1.1 200 OK\r\ncontent-type: application/json\r\ncontent-length: 5\r\n\r\nHTTP/1.1 200 OK\r\ncontent-type: application/json\r\ncontent-length: 5\r\n\r\n12345");
  Run.register "route: a handler exception is the server's 500 (dispatch does not catch it)" (fun () ->
    let none = Rc.make [] (fun _ -> []) (fun _ -> Ok ()) in
    let h = match W.dispatch [ W.arm (Nl_rt.Route.make Nl_rt.Ui.Get "/n" none enc dec) (fun _ () -> failwith "boom") ] with Ok h -> h | Error _ -> failwith "c" in
    match h (request "/n") with _ -> failwith "no exception" | exception Failure m -> Run.eq ~show:Fun.id m "boom");
  Run.register "route: make aborts on a bad pattern or a misplaced field" (fun () ->
    let none = Rc.make [ Rc.json_field "b" "b" ] (fun _ -> []) (fun _ -> Ok ()) in
    (* the serving hook makes an abort raise (as inside a Web handler) instead of exiting the runner *)
    let aborts f =
      let saved = !Nl_rt.serving in
      Nl_rt.serving := (fun () -> true);
      Fun.protect ~finally:(fun () -> Nl_rt.serving := saved) (fun () -> match f () with _ -> "no abort" | exception Nl_rt.Aborted m -> m)
    in
    Run.eq ~show:Fun.id (aborts (fun () -> ignore (Nl_rt.Route.make Nl_rt.Ui.Get "x" none enc dec))) "nl: Route.make: a pattern starts with /";
    Run.eq ~show:Fun.id (aborts (fun () -> ignore (Nl_rt.Route.make Nl_rt.Ui.Get "/x" none enc dec)))
      "nl: Route.make: field b is a JSON body value: a GET, HEAD or DELETE route takes path and query values only (route: params not visible to the checker; pass the derived `P-route-params` value directly)");
  (* a hand-written encoder's text is checked against its field's JSON shape before it is spliced *)
  Run.register "route: fetch refuses a hand-written codec's text that is not its field's JSON" (fun () ->
    let aborts f =
      let saved = !Nl_rt.serving in
      Nl_rt.serving := (fun () -> true);
      Fun.protect ~finally:(fun () -> Nl_rt.serving := saved) (fun () -> match f () with r -> "ok " ^ r | exception Nl_rt.Aborted m -> m)
    in
    let fs = [ Rc.field "n" "n" Rc.int_param; Rc.field "b" "b" Rc.bool_param; Rc.json_field "j" "j" ] in
    let fetch (n, b, j) =
      let p = Rc.make fs (fun () -> [ ("n", [ n ]); ("b", [ b ]); ("j", [ j ]) ]) (fun _ -> Ok ()) in
      aborts (fun () ->
          match (Ru.request (Nl_rt.Route.make Nl_rt.Ui.Post "/x" p enc dec) ()).body with Some b -> b | None -> "no body")
    in
    Run.eq ~show:Fun.id (fetch ("-1.5e3", "true", {|{"k":[1]}|})) {|ok {"n":-1.5e3,"b":true,"j":{"k":[1]}}|};
    Run.eq ~show:Fun.id (fetch ("0", "false", "null")) {|ok {"n":0,"b":false,"j":null}|};
    let num = "nl: Route.fetch: field n of the params encoder is not a finite JSON number" in
    List.iter (fun t -> Run.eq ~show:Fun.id (fetch (t, "true", "1")) num) [ {|1,"admin":true|}; ""; "01"; "1."; ".5"; "1e"; "+1"; "1e400"; "nan"; " 1" ];
    Run.eq ~show:Fun.id (fetch ("1", {|true,"admin":true|}, "1")) "nl: Route.fetch: field b of the params encoder is not true or false";
    let raw = "nl: Route.fetch: field j of the params encoder is not strict JSON text" in
    List.iter (fun t -> Run.eq ~show:Fun.id (fetch ("1", "true", t)) raw) [ {|1,"admin":true|}; "{"; "NaN"; "" ]);
  (* the route pass *)
  let pre =
    "(type reply (| (Done int) Stale) (derive to-req-json of-req-json))\n\
     (type dp (record (id : int) (tags : (list int)) (body : (option int))) (derive route-params))\n\
     (type qp (record (qid : int) (qs : (list Req.text))) (derive route-params))\n"
  in
  let mk ?(m = "Ui.Post") ?(p = "dp") pat = Printf.sprintf "(val r : (Route.t %s reply) (Route.make %s %s %s-route-params reply-to-req-json reply-of-req-json))\n" p m pat p in
  let codes src = Testlib.codes (pre ^ src) in
  let msgs src = List.map (fun (d : Nl.Diag.t) -> d.message) (List.filter (fun (d : Nl.Diag.t) -> String.starts_with ~prefix:"route/" d.code) (Testlib.diags (pre ^ src))) in
  Run.register "route: the checker accepts literal patterns whose fields fit" (fun () ->
    Run.eq ~show (codes (mk "\"/x/:id\"")) [];
    Run.eq ~show (codes (mk ~m:"Ui.Get" ~p:"qp" "\"/q/:qid\"")) [];
    Run.eq ~show (codes (mk ~m:"Ui.Delete" ~p:"qp" "\"/q\"")) [];
    Run.eq ~show (codes (mk "\"/\"")) []);
  Run.register "route: route/non-literal" (fun () ->
    Run.eq ~show (codes ("(val pat : string \"/x\")\n" ^ mk "pat")) [ "route/non-literal" ];
    Run.eq ~show (codes (mk "(String.concat \"\" [\"/x\" \"/y\"])")) [ "route/non-literal" ];
    Run.eq ~show (codes "(val f : (-> Ui.method string (Route.params dp) (-> reply Req.json-out) (-> Req.json (result reply (| (Json_error string)))) (Route.t dp reply)) Route.make)\n") [ "route/non-literal" ];
    Run.eq ~show (codes "(val f : (-> (-> reply Req.json-out) (-> Req.json (result reply (| (Json_error string)))) (Route.t dp reply)) (Route.make Ui.Post \"/x\" dp-route-params))\n") [ "route/non-literal" ];
    (* a parameter default naming Route.make is a value use *)
    Run.eq ~show
      (codes
         "(fn g ((p : string) (?mk : (-> Ui.method string (Route.params dp) (-> reply Req.json-out) (-> Req.json (result reply (| (Json_error string)))) (Route.t dp reply)) = Route.make) (u : unit)) : (Route.t dp reply) (mk Ui.Post p dp-route-params reply-to-req-json reply-of-req-json))\n")
      [ "route/non-literal" ]);
  Run.register "route: route/bad-pattern" (fun () ->
    Run.eq ~show (codes (mk "\"x\"")) [ "route/bad-pattern" ];
    Run.eq ~show (codes (mk "\"/x//y\"")) [ "route/bad-pattern" ];
    Run.eq ~show (codes (mk "\"/x/:id/:id\"")) [ "route/bad-pattern" ];
    Run.eq ~show (msgs (mk "\"/x y\"")) [ "segment `x y` has a byte outside a-z A-Z 0-9 - . _ ~" ]);
  Run.register "route: route/param-mismatch names the missing parameter and the fields" (fun () ->
    Run.eq ~show (codes (mk "\"/x/:nope\"")) [ "route/param-mismatch" ];
    Run.eq ~show (msgs (mk "\"/x/:nope/:other\"")) [ "`:nope` is not a field of `dp` (its fields: id, tags, body)"; "`:other` is not a field of `dp` (its fields: id, tags, body)" ];
    (* a params value the pass cannot see (a parameter): the names come from P's declaration *)
    Run.eq ~show (codes "(fn f ((c : (Route.params dp))) : (Route.t dp reply) (Route.make Ui.Post \"/x/:zz\" c reply-to-req-json reply-of-req-json))\n") [ "route/param-mismatch" ];
    Run.eq ~show (codes "(fn f ((c : (Route.params dp))) : (Route.t dp reply) (Route.make Ui.Post \"/x/:id\" c reply-to-req-json reply-of-req-json))\n") []);
  Run.register "route: route/param-type in the path and on Get/Head/Delete" (fun () ->
    Run.eq ~show (codes (mk "\"/x/:tags\"")) [ "route/param-type" ];
    Run.eq ~show (codes (mk "\"/x/:body\"")) [ "route/param-type" ];
    Run.eq ~show (codes (mk ~m:"Ui.Get" "\"/x\"")) [ "route/param-type" ];
    Run.eq ~show (codes (mk ~m:"Ui.Head" "\"/x/:id\"")) [ "route/param-type" ];
    Run.eq ~show (msgs (mk ~m:"Ui.Delete" "\"/x\"")) [ "field `body` of `dp` is a JSON body value: a `Delete` route takes path and query values only" ];
    Run.eq ~show (msgs (mk "\"/x/:tags\"")) [ "field `tags` of `dp` is in the path: a segment is one int, bool, Req.text, Date.t or enum value" ];
    (* every message is at most 160 bytes *)
    List.iter (fun m -> if String.length m > 160 then failwith m) (msgs (mk ~m:"Ui.Get" "\"/x/:tags/:aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa\"")));
  (* the method and the params value are followed through a same-file val and a local let, so the
     run-time Route.make abort is a static refusal there; a codec passed as a fn parameter is not inspected *)
  Run.register "route: param-type through a val method and a let-bound codec; a fn parameter is not inspected" (fun () ->
    let rr = "reply-to-req-json reply-of-req-json" in
    Run.eq ~show (codes ("(val m : Ui.method Ui.Get)\n(val r : (Route.t dp reply) (Route.make m \"/x\" dp-route-params " ^ rr ^ "))\n"))
      [ "route/param-type" ];
    Run.eq ~show
      (codes ("(fn f ((u : unit)) : (Route.t dp reply) (let ((c dp-route-params)) (Route.make Ui.Get \"/x\" c " ^ rr ^ ")))\n"))
      [ "route/param-type" ];
    Run.eq ~show
      (codes ("(fn f ((u : unit)) : (Route.t dp reply) (let ((m Ui.Delete) (c dp-route-params)) (Route.make m \"/x\" c " ^ rr ^ ")))\n"))
      [ "route/param-type" ];
    (* a let-bound Post method: the JSON field is fine *)
    Run.eq ~show
      (codes ("(fn f ((u : unit)) : (Route.t dp reply) (let ((m Ui.Post) (c dp-route-params)) (Route.make m \"/x\" c " ^ rr ^ ")))\n"))
      [];
    (* a lambda parameter hides the let-bound name *)
    Run.eq ~show
      (codes
         ("(fn f ((u : unit)) : (-> (Route.params qp) (Route.t qp reply)) (let ((c dp-route-params)) (lambda ((c : (Route.params qp))) (Route.make Ui.Get \"/q\" c "
        ^ rr ^ "))))\n"))
      [];
    (* a limit: a codec reaching Route.make as a fn parameter is not inspected (it aborts at run time) *)
    Run.eq ~show (codes ("(fn f ((c : (Route.params dp))) : (Route.t dp reply) (Route.make Ui.Get \"/x\" c " ^ rr ^ "))\n")) []);
  Run.register "route: scope counts routes by name and method" (fun () ->
    let src = pre ^ mk "\"/x/:id\"" ^ "(module M (val g : (Route.t qp reply) (Route.make Ui.Get \"/q\" qp-route-params reply-to-req-json reply-of-req-json)))\n" in
    let a = Nl.Driver.analyse ~target:Nl.Target.Ocaml ~file:"r.nl" src in
    let j = Nl.Scope.to_json (Nl.Scope.snapshot ~target:Nl.Target.Ocaml [ ("r.nl", a) ]) in
    let routes = match j with `Assoc l -> List.assoc "routes" l | _ -> `Null in
    Run.eq ~show:Fun.id (Yojson.Safe.to_string routes)
      {|{"names":["r.nl:M.g","r.nl:r"],"methods":{"Get":1,"Head":0,"Post":1,"Put":0,"Patch":0,"Delete":0}}|});
  Run.register "route: route.nli items: the server half is (target ocaml); types print" (fun () ->
    let root = Nl.Env.prelude () in
    let m = Hashtbl.find root.modules "Route" in
    let ty n = Nl.Ty.to_string (Nl.Ty.instantiate 1 (Hashtbl.find m.values n).scheme) in
    Run.eq ~show:Fun.id (ty "fetch") "(-> (Route.t a b) a Ui.request)";
    Run.eq ~show:Fun.id (ty "decode") "(-> (Route.t a b) Req.text (result b Route.failure))";
    Run.eq ~show (Testlib.codes ~target:Nl.Target.Melange "(type reply (| (Done int)) (derive to-req-json of-req-json))\n(type p (record (id : int)) (derive route-params))\n(val r : (Route.t p reply) (Route.make Ui.Post \"/x/:id\" p-route-params reply-to-req-json reply-of-req-json))\n(val a : Route.arm (Route.arm r (lambda ((_ : Web.request) (q : p)) (Done (. q id)))))\n")
      [ "emit/target-unsupported"; "emit/target-unsupported" ])

(* the behaviour of the Route items, each test named by the sentence it checks *)
let init_group () =
  Run.register "route: a Post route with no body fields still takes Content-Type: application/json and a JSON object body" (fun () ->
    let h = match W.dispatch [ W.arm (route ~fs:[] Nl_rt.Ui.Post "/e") (fun _ _ -> 1) ] with Ok h -> h | Error _ -> failwith "conflict" in
    let json = [ ("Host", "h"); ("Content-Type", "application/json") ] in
    let a ?headers body = show_answer (answer h (request ~meth:W.Post ?headers ~body "/e")) in
    Run.eq ~show:Fun.id (a ~headers:json "{}") "200 allow=- 1";
    Run.eq ~show:Fun.id (a "{}") ("415 allow=- " ^ err Rc.Unsupported_media "expected Content-Type: application/json");
    Run.eq ~show:Fun.id (a ~headers:json "") ("400 allow=- " ^ err Rc.Bad_params "body: expected a JSON object");
    Run.eq ~show:Fun.id (a ~headers:json "[]") ("400 allow=- " ^ err Rc.Bad_params "body: expected a JSON object"));
  Run.register "route: enum-param aborts when asked to write a value outside its case list" (fun () ->
    let e = Rc.enum_param "status" [ ("open", `Open); ("closed", `Closed) ] in
    let r = Testlib.abort_of (fun () -> Rc.put e `Other) in
    Run.eq ~show:Fun.id r "nl: Route.enum-param: value not in the case list";
    Run.eq ~show (Rc.put e `Closed) [ "closed" ])
