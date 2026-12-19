(* (derive route-params), its runtime Nl_rt.Route_core codecs, and the fixed Route-error body. *)

let read1 s =
  match (Nl.Reader.read_string ~file:"t.nl" s).tops with
  | [ t ] -> t.Nl.Sexp.form
  | _ -> failwith "read1: expected one form"

let counter () =
  let n = ref 100 in
  fun () -> incr n; !n

let expand_type s = Nl.Derive.expand_type ~fresh_mark:(counter ()) (read1 s)
let show = String.concat ","
let codes ds = List.map Nl.Diag.code ds
let msgs src = List.map (fun (d : Nl.Diag.t) -> d.message) (snd (expand_type src))
let show_opt f = function Some x -> "Some " ^ f x | None -> "None"

let init () =
  let open Nl_rt.Route_core in
  Run.register "route-params: codecs per type" (fun () ->
    let dec p s = p.dec s in
    Run.eq ~show:(show_opt string_of_int) (dec int_param "42") (Some 42);
    Run.eq ~show:Fun.id (int_param.enc (-7)) "-7";
    Run.eq ~show:(show_opt string_of_bool) (dec bool_param "true") (Some true);
    Run.eq ~show:(show_opt string_of_bool) (dec bool_param "false") (Some false);
    List.iter (fun s -> Run.eq ~show:(show_opt string_of_bool) (dec bool_param s) None) [ "True"; "1"; ""; "yes" ];
    Run.eq ~show:(show_opt Fun.id) (dec text_param "a/b c%") (Some "a/b c%");
    Run.eq ~show:Fun.id (text_param.enc "x y") "x y";
    (match dec date_param "2026-11-14" with Some d -> Run.eq ~show:Fun.id (date_param.enc d) "2026-11-14" | None -> failwith "date");
    List.iter (fun s -> if dec date_param s <> None then failwith s) [ "2026-13-01"; "2026-11-14T00:00:00Z"; "26-11-14"; "" ];
    let e = enum_param "status" [ ("open", `Open); ("Closed", `Closed) ] in
    Run.eq (dec e "open") (Some `Open);
    Run.eq (dec e "Open") None;
    Run.eq ~show:Fun.id (e.enc `Closed) "Closed";
    Run.eq ~show:Fun.id e.info.accepts "status";
    Run.eq (List.map (fun p -> p.json) [ int_param.info; bool_param.info; text_param.info; date_param.info; e.info ]) [ Num; Bool; Str; Str; Str ]);
  Run.register "route-params: int range is the browser's" (fun () ->
    let d = int_of_text in
    Run.eq (List.map d [ "0"; "7"; "-7"; "2147483647"; "-2147483648"; "1000000000" ])
      [ Some 0; Some 7; Some (-7); Some 2147483647; Some (-2147483648); Some 1000000000 ];
    List.iter
      (fun s -> if d s <> None then failwith ("accepted " ^ s))
      [ "2147483648"; "-2147483649"; "9999999999"; "12345678901"; "007"; "-0"; "+5"; ""; "-"; "1e3"; " 1"; "1 "; "0x10"; "1_000" ]);
  Run.register "route-params: one, many and their messages" (fun () ->
    let showr = function Ok n -> "Ok " ^ string_of_int n | Error m -> "Error " ^ m in
    Run.eq ~show:showr (one int_param "id" [ "5" ]) (Ok 5);
    Run.eq ~show:showr (one int_param "id" []) (Error "id: missing");
    Run.eq ~show:showr (one int_param "id" [ "1"; "2" ]) (Error "id: repeated");
    Run.eq ~show:showr (one int_param "id" [ "<script>" ]) (Error "id: expected int");
    Run.eq (many int_param "n" [ "3"; "1"; "2" ]) (Ok [ 3; 1; 2 ]);
    Run.eq (many int_param "n" []) (Ok []);
    Run.eq (many int_param "n" [ "1"; "x" ]) (Error "n: expected int");
    Run.eq (put int_param 4, put_list bool_param [ true; false ]) ([ "4" ], [ "true"; "false" ]);
    let f = list_field "tags" "t" text_param in
    Run.eq (f.name, f.wire, f.is_list, f.shape.accepts) ("tags", "t", true, "text"));
  Run.register "route-params: Route-error body" (fun () ->
    Run.eq ~show:Fun.id (error_json Bad_params "id: expected int") {|["Route-error","bad-params","id: expected int"]|};
    Run.eq ~show:Fun.id (error_json Server_error "a \"q\"\n") {|["Route-error","server-error","a \"q\"\n"]|};
    List.iter
      (fun c -> Run.eq (error_of_json (error_json c "t\x01\xc3\xa9")) (Some (c, "t\x01\xc3\xa9")))
      [ Bad_params; No_route; Method_not_allowed; Unsupported_media; Server_error ];
    Run.eq ~show:Fun.id (String.concat "," (List.map code_text [ Bad_params; No_route; Method_not_allowed; Unsupported_media; Server_error ]))
      "bad-params,no-route,method-not-allowed,unsupported-media,server-error";
    Run.eq (error_of_json " [ \"Route-error\" , \"no-route\" , \"\\u00e9\\ud83d\\ude00\\/\" ] ") (Some (No_route, "\xc3\xa9\xf0\x9f\x98\x80/"));
    List.iter
      (fun s -> if error_of_json s <> None then failwith ("accepted " ^ s))
      [ {|["Route-error","teapot","x"]|}; {|["Route-error","no-route"]|}; {|["Other","no-route","x"]|};
        {|["Route-error","no-route","x"] x|}; {|["Route-error","no-route","x",1]|}; {|["Route-error","no-route","\ud800"]|};
        "[\"Route-error\",\"no-route\",\"a\nb\"]"; {|["Route-error","no-route","\q"]|}; {|{"Route-error":1}|}; "" ]);
  Run.register "route-params: golden of a params record and an enum" (fun () ->
    let forms, ds =
      expand_type "(type q (record (id : int) (tags : (list Req.text) (key \"t\")) (on : Date.t) (st : status) (all : bool) (n : Req.text (opaque) (default (Req.of-string \"-\")))) (derive route-params))"
    in
    Run.eq ~show (codes ds) [];
    Run.eq ~show:Fun.id (String.concat "\n" (List.map Nl.Sexp.to_string forms)) {|(val q-route-params : (Route.params q) (Route.make-params [(Route.field "id" "id" Route.int-param) (Route.list-field "tags" "t" Route.text-param) (Route.field "on" "on" Route.date-param) (Route.field "st" "st" status-route-param) (Route.field "all" "all" Route.bool-param)] (lambda ((v#101 : q)) [(tuple "id" (Route.put Route.int-param (. v#101 id))) (tuple "t" (Route.put-list Route.text-param (. v#101 tags))) (tuple "on" (Route.put Route.date-param (. v#101 on))) (tuple "st" (Route.put status-route-param (. v#101 st))) (tuple "all" (Route.put Route.bool-param (. v#101 all)))]) (lambda ((get#101 : (-> string (list Req.text)))) (let? ((x-id#101 (Route.one Route.int-param "id" (get#101 "id"))) (x-tags#101 (Route.many Route.text-param "t" (get#101 "t"))) (x-on#101 (Route.one Route.date-param "on" (get#101 "on"))) (x-st#101 (Route.one status-route-param "st" (get#101 "st"))) (x-all#101 (Route.one Route.bool-param "all" (get#101 "all")))) (Ok {id x-id#101 tags x-tags#101 on x-on#101 st x-st#101 all x-all#101 n (Req.of-string "-")})))))|};
    let forms, ds = expand_type "(type status (| (Open (key \"open\")) Closed) (derive route-params))" in
    Run.eq ~show (codes ds) [];
    Run.eq ~show:Fun.id (String.concat "\n" (List.map Nl.Sexp.to_string forms))
      {|(val status-route-param : (Route.param status) (Route.enum-param "status" [(tuple "open" Open) (tuple "Closed" Closed)]))|};
    let items, _ = Nl.Derive.sig_items (read1 "(type q (derive route-params))") in
    Run.eq ~show:(String.concat "\n") (List.map Nl.Sexp.to_string items) [ "(type q)"; "(val q-route-params : (Route.params q))" ]);
  Run.register "route-params: list fields" (fun () ->
    let forms, ds = expand_type "(type q (record (ids : (list int)) (days : (list Date.t)) (sts : (list st))) (derive route-params))" in
    Run.eq ~show (codes ds) [];
    let text = Nl.Sexp.to_string (List.hd forms) in
    List.iter (Run.contains text)
      [ "(Route.list-field \"ids\" \"ids\" Route.int-param)"; "(Route.list-field \"days\" \"days\" Route.date-param)";
        "(Route.list-field \"sts\" \"sts\" st-route-param)"; "(Route.put-list Route.int-param (. v#101 ids))";
        "(Route.many st-route-param \"sts\" (get#101 \"sts\"))" ];
    (* a list of lists is no query value, so it is a body-only JSON field *)
    Run.eq ~show (codes (snd (expand_type "(type q (record (ids : (list (list int)))) (derive route-params))"))) []);
  Run.register "route-params: an unsupported field names the field and the accepted types" (fun () ->
    let accepted = "(int, bool, Req.text, Date.t, a nullary variant or a list of one)" in
    let refused ty why =
      let src = Printf.sprintf "(type q (record (id : int) (bad-one : %s)) (derive route-params))" ty in
      Run.eq ~show (codes (snd (expand_type src))) [ "expand/derive-unsupported" ];
      let m = List.hd (msgs src) in
      if String.length m > 160 then failwith ("over 160 bytes: " ^ m);
      Run.contains m "`route-params` field bad-one : ";
      Run.contains m why;
      Run.contains m accepted
    in
    refused "string" "type it `Req.text`";
    refused "char" "type it `Req.text`";
    refused "(list string)" "type it `Req.text`";
    refused "(option string)" "type it `Req.text`";
    refused "(tuple int char)" "type it `Req.text`";
    (* any other type is a body-only JSON field, written by to-req-json and read by
       of-req-json (Route.make refuses it in the path and on Get/Head/Delete) *)
    let body ty enc =
      let src = Printf.sprintf "(type q (record (id : int) (bad-one : %s)) (derive route-params))" ty in
      let forms, ds = expand_type src in
      Run.eq ~show (codes ds) [];
      let text = Nl.Sexp.to_string (List.hd forms) in
      List.iter (Run.contains text) [ "(Route.json-field \"bad-one\" \"bad-one\")"; "(Route.one-json "; "(Req.json-out-text "; enc ]
    in
    body "float" "Req.json-float";
    body "(option int)" "Req.json-null";
    body "(tuple int int)" "Req.json-array";
    body "Instant.t" "Instant.t-to-req-json";
    body "Decimal.cents" "Decimal.cents-to-req-json";
    (* a group member that is not a nullary variant is a body JSON value too (its own to-req-json / of-req-json) *)
    let forms, ds = expand_type "(type q (record (inner : r)) (derive route-params) (and r (record (x : int))))" in
    Run.eq ~show (codes ds) [];
    List.iter (Run.contains (Nl.Sexp.to_string (List.hd forms))) [ "(Route.json-field \"inner\" \"inner\")"; "r-to-req-json"; "r-of-req-json" ];
    (* a handle or provenance type is refused as by every other deriver, not read as a JSON field *)
    List.iter
      (fun (ty, why) ->
        let src = Printf.sprintf "(type q (record (id : int) (h : %s)) (derive route-params))" ty in
        Run.eq ~show (codes (snd (expand_type src))) [ "expand/derive-unsupported" ];
        Run.contains (List.hd (msgs src)) why)
      [ ("(Sql.query unit unit Sql.read)", "a query is a handle"); ("(Mssql.conn Mssql.rw)", "not data");
        ("(option Sql.config)", "holds the password"); ("Sql.row", "undecoded wire data");
        (* a secret is never a path, query or body value *)
        ("Secret.t", "`Secret.t` is never printed, serialised"); ("(list Secret.t)", "`Secret.t` is never printed, serialised");
        ("(option Secret.t)", "`Secret.t` is never printed, serialised") ];
    (* ... unless the field is opaque (it then needs a default, like any opaque field) *)
    Run.eq ~show (codes (snd (expand_type "(type q (record (id : int) (k : Secret.t (opaque) (default (Secret.of-string \"\")))) (derive route-params))"))) [];
    Run.eq ~show (codes (snd (expand_type "(type (q a) (record (x : a)) (derive route-params))"))) [ "expand/derive-unsupported" ];
    Run.eq ~show (codes (snd (expand_type "(type q (tuple int int) (derive route-params))"))) [ "expand/derive-unsupported" ];
    Run.eq ~show (codes (snd (expand_type "(type q (record (x : int (opaque))) (derive route-params))"))) [ "expand/derive-attr" ];
    Run.eq ~show (codes (snd (expand_type "(type q (record (x : int (key \"w\")) (y : int (key \"w\"))) (derive route-params))"))) [ "expand/derive-key-dup" ]);
  Run.register "route-params: a variant with a payload is refused" (fun () ->
    let src = "(type st (| Open (Blocked int)) (derive route-params))" in
    Run.eq ~show (codes (snd (expand_type src))) [ "expand/derive-unsupported" ];
    Run.contains (List.hd (msgs src)) "constructor Blocked has a payload";
    Run.eq ~show (codes (snd (expand_type "(type st (| Open (Unknown Req.text)) (derive route-params))"))) [ "expand/derive-unsupported" ]);
  Run.register "route-params: typechecks, emits under both targets, counts no provenance" (fun () ->
    let src =
      "(type st (| (Open (key \"open\")) Closed) (derive route-params))\n\
       (type q (record (id : int) (t : (list Req.text)) (on : Date.t) (s : st) (b : bool)) (derive route-params))\n"
    in
    Run.eq ~show (Testlib.codes src) [];
    Run.eq ~show (Testlib.codes ~target:Nl.Target.Melange src) [];
    Run.eq ~show (List.map Nl.Diag.code (Testlib.emit_diags src)) [];
    let a = Nl.Driver.analyse ~send:false ~file:"t.nl" src in
    Run.eq a.trust.provenance 0);
  Run.register "route-params: derived codecs run (nl test)" (fun () ->
    let root = Run.repo_root () in
    let exe = Filename.concat root "nl/_build/default/bin/main.exe" in
    let file = Filename.concat root "nl/tests/unit/prelude/route-params.nl" in
    let argv = [| exe; "test"; "--seed"; "1"; "--format"; "json"; file |] in
    let ((o, _, e) as p) = Unix.open_process_args_full exe argv (Unix.environment ()) in
    let out = In_channel.input_all o and err = In_channel.input_all e in
    let code = match Unix.close_process_full p with Unix.WEXITED n -> n | _ -> -1 in
    if code <> 0 then failwith (Printf.sprintf "nl test exited %d:\n%s%s" code out err);
    Run.contains out {|"passed":6|};
    Run.contains out {|"failed":0|})
