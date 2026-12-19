(* Req.json, its runtime Nl_rt.Req_json, the Decimal <a>-of-req-json hooks, and (derive of-req-json) run
   end to end through nl test. *)

let show = String.concat ","
let show_view = function
  | Nl_rt.Req_json.Null -> "Null"
  | Bool b -> "Bool " ^ string_of_bool b
  | Int n -> "Int " ^ string_of_int n
  | Float x -> "Float " ^ string_of_float x
  | String s -> "String " ^ s
  | List l -> Printf.sprintf "List %d" (List.length l)
  | Assoc l -> "Assoc " ^ show (List.map fst l)

let analyse src = Nl.Driver.analyse ~send:false ~file:"t.nl" src
let error_codes (a : Nl.Driver.analysis) = List.map Nl.Diag.code (List.filter Nl.Diag.is_error a.diags)

let tmp files =
  let d = Testlib.temp_dir "nl-req-json" "" in
  List.iter (fun (n, c) -> Out_channel.with_open_bin (Filename.concat d n) (fun oc -> output_string oc c)) files;
  d

let with_nli nli =
  snd (Testlib.run ~send:false ~file:(Filename.concat (tmp [ ("x.nli", nli) ]) "t.nl") "(import X (ocaml \"x.nli\"))\n")

let init () =
  Run.register "req-json: json? parses or is None" (fun () ->
    let open Nl_rt.Req_json in
    List.iter (fun s -> if json_opt s <> None then failwith ("parsed " ^ s)) [ "{"; ""; "[1,"; "nan"; "{\"a\":}" ];
    (match json_opt "[1,2]" with Some (`List [ `Int 1; `Int 2 ]) -> () | _ -> failwith "[1,2]");
    (* strict: Yojson's extensions are refused, as JSON.parse refuses them *)
    List.iter (fun s -> if json_opt s <> None then failwith ("parsed " ^ s))
      [ "NaN"; "-Infinity"; "[1,Infinity]"; "{\"a\":{\"b\":NaN}}"; "(1,2)"; "<\"A\">"; "<\"A\":1>"; "[(1)]" ];
    if json_opt "[1, 2.5e400]" <> None then failwith "2.5e400 overflows to infinity";
    (* any `/` outside a string is refused, so comments are; unquoted keys stay accepted *)
    List.iter (fun s -> if json_opt s <> None then failwith ("comment parsed " ^ s)) [ "[1 /* c */]"; "[1 // c\n]"; "/**/[1]" ];
    (match json_opt "{a:1}" with Some (`Assoc [ ("a", `Int 1) ]) -> () | _ -> failwith "unquoted key refused");
    (* Req.json-of-tree writes strict JSON through Json_write, extensions included as their view *)
    Run.eq ~show:Fun.id
      (to_out (`Assoc [ ("t", `Tuple [ `Intlit "123456789012345678901"; `Variant ("C", Some `Null); `Variant ("D", None) ]); ("f", `Float 2.0); ("s", `String "a\"\001") ]))
      {|{"t":[123456789012345678901,["C",null],["D"]],"f":2.0,"s":"a\"\u0001"}|};
    match json_opt "{\"k\":\"v\"}" with Some (`Assoc [ ("k", `String "v") ]) -> () | _ -> failwith "object");
  Run.register "req-json: view" (fun () ->
    let v j = show_view (Nl_rt.Req_json.view j) in
    let eq = Run.eq ~show:Fun.id in
    eq (v `Null) "Null";
    eq (v (`Bool true)) "Bool true";
    eq (v (`Int 3)) "Int 3";
    eq (v (`Intlit "12")) "Int 12";
    eq (v (`Intlit "99999999999999999999")) "String 99999999999999999999";
    eq (v (`Float 1.5)) "Float 1.5";
    eq (v (`String "x")) "String x";
    eq (v (`List [ `Null; `Null ])) "List 2";
    eq (v (`Tuple [ `Null ])) "List 1";
    eq (v (`Variant ("C", None))) "List 1";
    eq (v (`Variant ("C", Some `Null))) "List 2";
    eq (v (`Assoc [ ("a", `Null); ("b", `Null) ])) "Assoc a,b");
  Run.register "req-json: member? and json-to-text" (fun () ->
    let open Nl_rt.Req_json in
    let kvs = [ ("a", `Int 1); ("b", `String "x"); ("a", `Int 2) ] in
    Run.eq (member_opt "a" kvs) (Some (`Int 1));
    Run.eq (member_opt "b" kvs) (Some (`String "x"));
    Run.eq (member_opt "c" kvs) None;
    Run.eq ~show:Fun.id (to_text (`Assoc [ ("k", `List [ `Int 1; `String "<b>" ]) ])) {|{"k":[1,"<b>"]}|});
  Run.register "req-json: Decimal <a>-of-req-json hooks" (fun () ->
    let show_r = function Ok n -> "Ok " ^ string_of_int n | Error (`Json_error m) -> "Error " ^ m in
    let eq = Run.eq ~show:show_r in
    let bad2 = Error (`Json_error "expected a decimal with at most 2 fraction digits") in
    eq (Nl_rt.Decimal.cents_of_req_json (`String "12.34")) (Ok 1234);
    eq (Nl_rt.Decimal.cents_of_req_json (`Int 12)) (Ok 1200);
    eq (Nl_rt.Decimal.cents_of_req_json (`String "nan")) bad2;
    eq (Nl_rt.Decimal.cents_of_req_json (`String "12.345")) bad2;
    (* a JSON float is refused (strings or whole units only), unlike cents-of-yojson *)
    eq (Nl_rt.Decimal.cents_of_req_json (`Float 1.5)) bad2;
    eq (Nl_rt.Decimal.cents_of_yojson_row (`Float 1.5)) (Ok 150);
    eq (Nl_rt.Decimal.cents_of_req_json `Null) bad2;
    eq (Nl_rt.Decimal.pnl_of_req_json (`String "-1.50")) (Ok (-150));
    eq (Nl_rt.Decimal.ticks_of_req_json (`String "12.5000")) (Ok 125000);
    eq (Nl_rt.Decimal.micros_of_req_json (`String "0.000001")) (Ok 1);
    eq (Nl_rt.Decimal.bp_of_req_json (`String "-1")) (Ok (-10000));
    let src = List.assoc "Decimal" Nl.Nli.prelude_files in
    List.iter
      (fun a ->
        Run.contains src
          (Printf.sprintf "(val %s-of-req-json : (-> Req.json (result %s (| (Json_error string)))) (shim \"Nl_rt.Decimal.%s_of_req_json\") (pure))" a a a))
      [ "cents"; "pnl"; "ticks"; "micros"; "bp" ]);
  Run.register "req-json: the prelude items type and are pure" (fun () ->
    let src = List.assoc "Req" Nl.Nli.prelude_files in
    List.iter (Run.contains src)
      [ "(type json opaque (shim \"Nl_rt.Req_json.t\") sendable";
        "(type json-view (| Null (Bool bool) (Int int) (Float float) (String text) (List (list json)) (Assoc (list (tuple text json))))";
        "(val json? : (-> text (option json)) (shim \"Nl_rt.Req_json.json_opt\") (pure))";
        "(val view-json : (-> json json-view) (shim \"Nl_rt.Req_json.view\") (pure))";
        "(val member? : (-> string (list (tuple text json)) (option json)) (shim \"Nl_rt.Req_json.member_opt\") (pure))";
        "(val json-to-text : (-> json text) (shim \"Nl_rt.Req_json.to_text\") (pure))" ];
    (* no constructor from a plain string *)
    Run.eq ~show (Testlib.codes "(fn f ((s : string)) : (option Req.json) (Req.json? s))") [ "type/mismatch" ];
    (* a view's string is request text: it reaches a string only through a gate *)
    Run.eq ~show
      (Testlib.codes "(fn f ((j : Req.json)) : string (match (Req.view-json j) ((Req.String s) s) (_ \"\")))")
      [ "type/mismatch" ];
    Run.eq ~show
      (Testlib.codes
         "(fn f ((j : Req.json)) : string (match (Req.view-json j) ((Req.String s) (match (Req.slug? s) ((Some g) g) (None \"\"))) (_ \"\")))")
      []);
  Run.register "req-json: derived decoders run (nl test)" (fun () ->
    let root = Run.repo_root () in
    let exe = Filename.concat root "nl/_build/default/bin/main.exe" in
    let file = Filename.concat root "nl/tests/unit/prelude/req-json.nl" in
    let argv = [| exe; "test"; "--seed"; "1"; "--format"; "json"; file |] in
    let ((o, _, e) as p) = Unix.open_process_args_full exe argv (Unix.environment ()) in
    let out = In_channel.input_all o and err = In_channel.input_all e in
    let code = match Unix.close_process_full p with Unix.WEXITED n -> n | _ -> -1 in
    if code <> 0 then failwith (Printf.sprintf "nl test exited %d:\n%s%s" code out err);
    Run.contains out {|"passed":8|};
    Run.contains out {|"failed":0|});
  Run.register "req-json: yojson and of-req-json agree (nl test)" (fun () ->
    let root = Run.repo_root () in
    let exe = Filename.concat root "nl/_build/default/bin/main.exe" in
    let file = Filename.concat root "nl/tests/unit/prelude/reply-agree.nl" in
    let argv = [| exe; "test"; "--seed"; "1"; "--format"; "json"; file |] in
    let ((o, _, e) as p) = Unix.open_process_args_full exe argv (Unix.environment ()) in
    let out = In_channel.input_all o and err = In_channel.input_all e in
    let code = match Unix.close_process_full p with Unix.WEXITED n -> n | _ -> -1 in
    if code <> 0 then failwith (Printf.sprintf "nl test exited %d:\n%s%s" code out err);
    Run.contains out {|"passed":5|};
    Run.contains out {|"failed":0|});
  Run.register "req-json: a derived variant decoder counts no provenance" (fun () ->
    let a = analyse "(type t (| A (B Req.text) (C int Req.text)) (derive of-req-json))\n(type r (record (k : t) (v : (list Req.text))) (derive of-req-json))\n" in
    Run.eq ~show (error_codes a) [];
    Run.eq a.trust.provenance 0);
  Run.register "req-json: Req.json and its view are tainted in a user .nli" (fun () ->
    let codes nli = List.map Nl.Diag.code (List.filter Nl.Diag.is_error (with_nli nli)) in
    Run.eq ~show (codes "(val f : (-> Req.json string))") [ "nli/provenance-audit" ];
    Run.eq ~show (codes "(val f : (-> Req.json-view string))") [ "nli/provenance-audit" ];
    (* the writer fragment is request text too (11 §6) *)
    Run.eq ~show (codes "(val f : (-> Req.json-out string))") [ "nli/provenance-audit" ];
    Run.eq ~show (codes "(val f : (-> Req.json-out Req.text))") [];
    (* json-out is minted (11 §6 clause (b)), as Html.t is: no user .nli builds one *)
    Run.eq ~show (codes "(val f : (-> string Req.json-out))") [ "nli/provenance-audit" ];
    Run.eq ~show (codes "(val f : (-> int (list Req.json-out)))") [ "nli/provenance-audit" ];
    Run.eq ~show (codes "(val v : Req.json-out)") [ "nli/provenance-audit" ];
    Run.eq ~show (codes "(val f : (-> (-> Req.json-out unit) unit))") [ "nli/provenance-audit" ];
    Run.eq ~show (codes "(val f : (-> string Req.json-out) (audit \"a fixed fragment\"))") [];
    Run.eq ~show (codes "(val f : (-> Req.json string) (audit \"trusted\"))") [];
    Run.eq ~show (codes "(val f : (-> Req.json Req.text))") [];
    Run.eq ~show (codes "(val f : (-> Req.json int))") [])
