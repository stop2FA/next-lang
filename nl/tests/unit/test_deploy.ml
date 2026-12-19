(* Nl_rt.Deploy, the pure half of Deploy.select, over a
   stub lookup. Nothing here reads the process environment: [getenv] is a parameter and NL_DEPLOY is never set. *)
module D = Nl_rt.Deploy

let settings_of = function D.Dev s | D.Test s | D.Staging s | D.Prod s -> s

let show_r = function
  | Ok sel -> "Ok " ^ D.name_of sel ^ " " ^ D.host (settings_of sel)
  | Error e -> "Error " ^ Format.asprintf "%a" D.pp_error e

let site ?(dev = D.dev_settings ~host:"dev.local" ~port:5432 ~database:"app" ~user:"app" ~password_env:"APP_PW")
    ?(staging = D.no_staging) () =
  D.make_table ~dev
    ~test:(D.test_settings ~host:"test.local" ~port:5433 ~database:"app_test" ~user:"tester" ~password_env:"TEST_PW")
    ~staging
    ~prod:(D.prod_settings ~host:"db.example" ~port:5434 ~database:"app" ~user:"app" ~password_env:"PROD_PW")

(* a lookup that answers only NL_DEPLOY *)
let env v name = if name = "NL_DEPLOY" then v else None
let select ?(under_test = false) ?(t = site ()) v = show_r (D.select_with ~getenv:(env v) ~under_test t)

let init () =
  Run.register "deploy: unset is Unset" (fun () -> Run.eq ~show:Fun.id (select None) "Error Unset");
  Run.register "deploy: only the four exact names" (fun () ->
    List.iter
      (fun v -> Run.eq ~show:Fun.id (select (Some v)) (Printf.sprintf "Error (Unknown %S)" v))
      [ "nowhere"; "PROD"; " prod"; "prod "; "Prod"; ""; "production"; "dev\n" ];
    Run.eq ~show:(fun l -> String.concat "," (List.map (function Some s -> s | None -> "-") l))
      (List.map D.env_of_string [ "dev"; "test"; "staging"; "prod"; "PROD"; " prod"; "stage" ])
      [ Some "dev"; Some "test"; Some "staging"; Some "prod"; None; None; None ]);
  Run.register "deploy: Unknown text is clipped to 40 bytes on a UTF-8 boundary" (fun () ->
    let long = String.make 39 'x' ^ "\xc3\xa9" ^ "tail" in
    (match D.select_with ~getenv:(env (Some long)) ~under_test:false (site ()) with
    | Error (D.Unknown s) -> Run.eq ~show:Fun.id s (String.make 39 'x')
    | _ -> failwith "not Unknown");
    match D.select_with ~getenv:(env (Some (String.make 60 'y'))) ~under_test:false (site ()) with
    | Error (D.Unknown s) -> Run.eq (String.length s) 40
    | _ -> failwith "not Unknown");
  Run.register "deploy: the four accept arms" (fun () ->
    let t = site ~staging:(D.staging_settings ~host:"stage.local" ~port:1 ~database:"s" ~user:"s" ~password_env:"S_PW") () in
    Run.eq ~show:Fun.id (select ~t (Some "dev")) "Ok dev dev.local";
    Run.eq ~show:Fun.id (select ~t (Some "test")) "Ok test test.local";
    Run.eq ~show:Fun.id (select ~t (Some "staging")) "Ok staging stage.local";
    Run.eq ~show:Fun.id (select ~t (Some "prod")) "Ok prod db.example";
    (match D.select_with ~getenv:(env (Some "prod")) ~under_test:false t with
    | Ok (D.Prod s) ->
        Run.eq (D.host s, D.port s, D.database s, D.user s, D.password_env s) ("db.example", 5434, "app", "app", "PROD_PW");
        Run.eq (s.D.env_name, s.D.available) ("prod", true)
    | _ -> failwith "not Prod");
    match D.select_with ~getenv:(env (Some "test")) ~under_test:false t with Ok (D.Test _) -> () | _ -> failwith "not Test");
  Run.register "deploy: a no-<env> entry is Unavailable" (fun () ->
    Run.eq ~show:Fun.id (select (Some "staging")) "Error (Unavailable \"staging\")";
    Run.eq ~show:Fun.id (select ~t:(site ~dev:D.no_dev ()) (Some "dev")) "Error (Unavailable \"dev\")";
    List.iter
      (fun (s : D.settings) -> Run.eq (s.available, s.host, s.port, s.database, s.user, s.password_env) (false, "", 0, "", "", ""))
      [ D.no_dev; D.no_test; D.no_staging; D.no_prod ];
    Run.eq ~show:(String.concat ",") (List.map (fun (s : D.settings) -> s.env_name) [ D.no_dev; D.no_test; D.no_staging; D.no_prod ])
      [ "dev"; "test"; "staging"; "prod" ]);
  Run.register "deploy: under the test mark only test is accepted" (fun () ->
    let under_test = true in
    Run.eq ~show:Fun.id (select ~under_test (Some "prod")) "Error (Under-test \"prod\")";
    Run.eq ~show:Fun.id (select ~under_test (Some "dev")) "Error (Under-test \"dev\")";
    (* the mark is checked before availability: staging is no-staging here *)
    Run.eq ~show:Fun.id (select ~under_test (Some "staging")) "Error (Under-test \"staging\")";
    Run.eq ~show:Fun.id (select ~under_test (Some "test")) "Ok test test.local";
    Run.eq ~show:Fun.id (select ~under_test None) "Error Unset";
    Run.eq ~show:Fun.id (select ~under_test (Some "PROD")) "Error (Unknown \"PROD\")";
    (* a no-test entry under the mark is Unavailable, not accepted *)
    Run.eq ~show:Fun.id (select ~under_test ~t:(D.make_table ~dev:D.no_dev ~test:D.no_test ~staging:D.no_staging ~prod:D.no_prod) (Some "test"))
      "Error (Unavailable \"test\")";
    (* the mark outside a test child is off, and nothing but Test.child sets it *)
    Run.eq (Nl_rt.under_test ()) false);
  Run.register "deploy: only NL_DEPLOY is read" (fun () ->
    let asked = ref [] in
    let getenv n = asked := n :: !asked; if n = "NL_DEPLOY" then Some "dev" else Some "prod" in
    ignore (D.select_with ~getenv ~under_test:false (site ()));
    Run.eq ~show:(String.concat ",") !asked [ "NL_DEPLOY" ]);
  (* the mark the Eio wrappers pass. The wrappers themselves read the real process environment
     (Sys.getenv_opt) and are not unit-tested here: NL_TEST_CHILD is never set in this process. *)
  Run.register "deploy: marked is the in-process mark or NL_TEST_CHILD=1" (fun () ->
    let only v name = if name = "NL_TEST_CHILD" then v else None in
    Run.eq
      (List.map
         (fun (v, in_process) -> D.marked ~getenv:(only v) ~in_process)
         [ (None, false); (Some "1", false); (None, true); (Some "1", true) ])
      [ false; true; true; true ];
    (* only the exact text 1; the lookup is asked for NL_TEST_CHILD alone *)
    Run.eq (List.map (fun v -> D.marked ~getenv:(only (Some v)) ~in_process:false) [ ""; "0"; "true"; " 1" ]) [ false; false; false; false ];
    let asked = ref [] in
    ignore (D.marked ~getenv:(fun n -> asked := n :: !asked; None) ~in_process:false);
    Run.eq ~show:(String.concat ",") !asked [ "NL_TEST_CHILD" ]);
  (* config-of's refusals in one place *)
  Run.register "deploy: check is availability, then the mark, then the password" (fun () ->
    let pw name = if name = "PROD_PW" || name = "TEST_PW" then Some "s3cret" else None in
    let r = function Ok p -> "Ok " ^ p | Error e -> "Error " ^ Format.asprintf "%a" D.pp_error e in
    let prod = D.prod_settings ~host:"db.example" ~port:1 ~database:"d" ~user:"u" ~password_env:"PROD_PW" in
    let test = D.test_settings ~host:"t" ~port:1 ~database:"d" ~user:"u" ~password_env:"TEST_PW" in
    Run.eq ~show:(String.concat " | ")
      [ r (D.check ~getenv:pw ~under_test:true D.no_prod); r (D.check ~getenv:pw ~under_test:true prod);
        r (D.check ~getenv:(fun _ -> None) ~under_test:false prod); r (D.check ~getenv:(fun _ -> Some "") ~under_test:false prod);
        r (D.check ~getenv:pw ~under_test:false prod); r (D.check ~getenv:pw ~under_test:true test) ]
      [ "Error (Unavailable \"prod\")"; "Error (Under-test \"prod\")"; "Error (Password-unset \"PROD_PW\")";
        "Error (Password-unset \"PROD_PW\")"; "Ok s3cret"; "Ok s3cret" ]);
  Run.register "deploy: name_of" (fun () ->
    let s = D.no_dev in
    Run.eq ~show:(String.concat ",") (List.map D.name_of [ D.Dev s; D.Test s; D.Staging s; D.Prod s ]) [ "dev"; "test"; "staging"; "prod" ]);
  Run.register "deploy: pp_error and equal_error" (fun () ->
    Run.eq ~show:(String.concat " | ")
      (List.map (Format.asprintf "%a" D.pp_error)
         [ D.Unset; D.Unknown "x"; D.Unavailable "staging"; D.Under_test "prod"; D.Password_unset "PROD_PW" ])
      [ "Unset"; "(Unknown \"x\")"; "(Unavailable \"staging\")"; "(Under-test \"prod\")"; "(Password-unset \"PROD_PW\")" ];
    Run.eq (D.equal_error (D.Under_test "prod") (D.Under_test "prod"), D.equal_error (D.Under_test "prod") (D.Unavailable "prod"),
            D.equal_error D.Unset D.Unset, D.equal_error (D.Unknown "a") (D.Unknown "b"))
      (true, false, true, false));
  (* the two config-of vals, (target ocaml), not pure; the phantom is free in the
     argument only, so neither mints a settings *)
  Run.register "nli: Sql.config-of and Mssql.config-of print" (fun () ->
    let root = Nl.Env.prelude () in
    let ty m n = Nl.Ty.to_string (Nl.Ty.instantiate 1 (Hashtbl.find (Hashtbl.find root.modules m).values n).scheme) in
    Run.eq ~show:Fun.id (ty "Sql" "config-of") "(-> Eio.env (Deploy.settings a) (result Sql.config Deploy.error))";
    Run.eq ~show:Fun.id (ty "Mssql" "config-of")
      "(-> Eio.env (~tls : Mssql.tls) (~trust : Mssql.trust) (Deploy.settings a) (result Mssql.config Deploy.error))";
    List.iter
      (fun (m, file) ->
        let src = List.assoc m Nl.Nli.prelude_files in
        match Nl.Nli.parse ~prelude:true ~file src with
        | Error _ -> failwith (file ^ " does not parse")
        | Ok items -> (
            match List.find_map (function Nl.Nli.NVal { name = "config-of"; attrs; _ } -> Some attrs | _ -> None) items with
            | None -> failwith (file ^ " lacks config-of")
            | Some attrs -> Run.eq (List.mem Nl.Nli.Pure attrs, List.mem (Nl.Nli.Target "ocaml") attrs) (false, true)))
      [ ("Sql", "sql.nli"); ("Mssql", "mssql.nli") ]);
  (* the .nli surface: every val pure but select, which is (target ocaml); the
     phantom mints are the four *-settings and the four no-* constants, one per environment *)
  Run.register "nli: deploy.nli parses; select is the one ocaml-only, non-pure val" (fun () ->
    let src = match List.assoc_opt "Deploy" Nl.Nli.prelude_files with Some s -> s | None -> failwith "no prelude Deploy" in
    match Nl.Nli.parse ~prelude:true ~file:"deploy.nli" src with
    | Error ds -> failwith (String.concat "; " (List.map (fun (d : Nl.Diag.t) -> d.message) ds))
    | Ok items ->
        let vals = List.filter_map (function Nl.Nli.NVal { name; attrs; _ } -> Some (name, attrs) | _ -> None) items in
        Run.eq ~show:(String.concat ",") (List.map fst vals)
          [ "dev-settings"; "test-settings"; "staging-settings"; "prod-settings"; "no-dev"; "no-test"; "no-staging"; "no-prod"; "table";
            "pp-error"; "equal-error"; "select"; "name-of"; "host"; "port"; "database"; "user"; "password-env" ];
        List.iter
          (fun (n, attrs) ->
            let pure = List.mem Nl.Nli.Pure attrs and ocaml = List.mem (Nl.Nli.Target "ocaml") attrs in
            Run.eq ~show:(fun (a, b) -> Printf.sprintf "%s pure=%b ocaml=%b" n a b) (pure, ocaml) (n <> "select", n = "select"))
          vals;
        let root = Nl.Env.prelude () in
        let m = Hashtbl.find root.modules "Deploy" in
        let ty n = Nl.Ty.to_string (Nl.Ty.instantiate 1 (Hashtbl.find m.values n).scheme) in
        Run.eq ~show:Fun.id (ty "select") "(-> Eio.env Deploy.table (result Deploy.selected Deploy.error))";
        Run.eq ~show:Fun.id (ty "no-prod") "(Deploy.settings Deploy.prod)";
        (* the result phantom of every val is closed: no val mints a (settings e) for a free e *)
        Hashtbl.iter
          (fun n (v : Nl.Env.value_info) ->
            let rec result t = match Nl.Ty.repr t with Nl.Ty.TArrow (_, _, b) -> result b | t -> t in
            match Nl.Ty.repr (result v.scheme.body) with
            | Nl.Ty.TCon ({ name = "settings"; _ }, [ a ]) -> (
                match Nl.Ty.repr a with Nl.Ty.TVar _ -> failwith (n ^ " mints a free settings phantom") | _ -> ())
            | _ -> ())
          m.values)
