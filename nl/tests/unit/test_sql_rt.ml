(* Nl_rt.Sql's values, rows and query records, and the wire hooks of Time, Decimal and Req *)
module S = Nl_rt.Sql

let show_list l = "[" ^ String.concat "; " l ^ "]"
let show_v = function None -> "NULL" | Some s -> Printf.sprintf "%S" s
let show_vo = function None -> "None" | Some v -> "Some " ^ show_v v
let show_io = function None -> "None" | Some n -> "Some " ^ string_of_int n
let show_bo = function None -> "None" | Some b -> "Some " ^ string_of_bool b
let show_ir = function Ok n -> "Ok " ^ string_of_int n | Error s -> Printf.sprintf "Error %S" s
let is_error = function Ok _ -> false | Error _ -> true

let init () =
  Run.register "sql-rt: values" (fun () ->
    Run.eq ~show:show_io (S.to_int_opt (S.of_int 42)) (Some 42);
    Run.eq ~show:show_io (S.to_int_opt (Some "4x")) None;
    Run.eq ~show:show_io (S.to_int_opt (Some "-7")) (Some (-7));
    Run.eq ~show:show_io (S.to_int_opt (Some "1_000")) None;
    Run.eq ~show:show_io (S.to_int_opt S.null) None;
    Run.eq ~show:show_bo (S.to_bool_opt (Some "t")) (Some true);
    Run.eq ~show:show_bo (S.to_bool_opt (Some "false")) (Some false);
    Run.eq ~show:show_bo (S.to_bool_opt (Some "yes")) None;
    Run.eq ~show:show_bo (S.to_bool_opt (S.of_bool true)) (Some true);
    Run.eq (S.is_null S.null) true;
    Run.eq (S.is_null (S.of_string "")) false;
    Run.eq ~show:show_v (S.of_option S.of_int None) S.null;
    Run.eq ~show:show_v (S.of_option S.of_int (Some 3)) (Some "3");
    Run.eq ~show:show_v (S.of_req_text (Nl_rt.Req.of_string "x")) (Some "x");
    Run.eq (S.to_float_opt (S.of_float 0.1)) (Some 0.1);
    Run.eq (S.to_float_opt (Some "1.5e3")) (Some 1500.);
    Run.eq (S.to_float_opt (Some "0x10")) None;
    Run.eq ~show:show_vo (Option.map (fun s -> Some s) (S.to_string_opt (Some "a"))) (Some (Some "a")));
  Run.register "sql-rt: rows" (fun () ->
    let r = S.row_of_list [ ("a", Some "1"); ("b", None) ] in
    Run.eq ~show:show_vo (S.column_opt r "a") (Some (Some "1"));
    Run.eq ~show:show_vo (S.column_opt r "b") (Some None);
    Run.eq ~show:show_vo (S.column_opt r "c") None;
    Run.eq ~show:show_list (S.columns r) [ "a"; "b" ]);
  Run.register "sql-rt: duplicate column" (fun () ->
    let r = S.row_of_list [ ("id", Some "1"); ("id", Some "2") ] in
    Run.eq ~show:show_vo (S.column_opt r "id") (Some (Some "1"));
    Run.eq ~show:show_list (S.columns r) [ "id"; "id" ]);
  Run.register "sql-rt: query" (fun () ->
    let params (a, b) = [ ("a", S.of_int a); ("b", S.of_string b) ] in
    let q = S.read_query "select @a, @a, @b" params S.no_rows in
    Run.eq ~show:Fun.id (S.text_of q) "select $1, $1, $2";
    Run.eq ~show:show_list (S.param_names q) [ "a"; "b" ];
    Run.eq (q.params (1, "x")) [ ("a", Some "1"); ("b", Some "x") ];
    Run.eq (q.rows (S.row_of_list [])) (Ok ());
    Run.eq (q.conflicts "orders_pkey") None;
    Run.eq (S.no_params ()) [];
    let w = S.write_query "insert into orders values (@a, @b)" params S.no_rows S.any_conflict_of_sql in
    Run.eq ~show:Fun.id (S.text_of w) "insert into orders values ($1, $2)";
    Run.eq (w.conflicts "orders_pkey") (Some (S.Constraint "orders_pkey")));
  Run.register "sql-rt: escape" (fun () ->
    Run.eq ~show:Fun.id (S.escape_like "50%_off\\") "50\\%\\_off\\\\";
    Run.eq ~show:Fun.id (S.escape_like "plain") "plain");
  Run.register "sql-rt: hooks" (fun () ->
    let module D = Nl_rt.Decimal in
    let module T = Nl_rt.Time in
    Run.eq ~show:show_ir (D.cents_of_sql (Some "12.30")) (Ok 1230);
    List.iter
      (fun v -> if not (is_error (D.cents_of_sql v)) then failwith ("cents_of_sql accepted " ^ show_v v))
      [ Some "-1.00"; Some "12.345"; Some "12.3"; Some "12"; None ];
    Run.eq ~show:show_v (D.cents_to_sql 1230) (Some "12.30");
    Run.eq ~show:show_ir (D.pnl_of_sql (Some "-1.00")) (Ok (-100));
    Run.eq ~show:show_v (D.pnl_to_sql (-100)) (Some "-1.00");
    Run.eq ~show:show_ir (D.ticks_of_sql (Some "1.2500")) (Ok 12500);
    Run.eq (is_error (D.ticks_of_sql (Some "1.25"))) true;
    Run.eq ~show:show_v (D.ticks_to_sql 12500) (Some "1.2500");
    Run.eq ~show:show_ir (D.micros_of_sql (Some "0.000001")) (Ok 1);
    Run.eq ~show:show_v (D.micros_to_sql 1) (Some "0.000001");
    Run.eq ~show:show_ir (D.bp_of_sql (Some "-0.5000")) (Ok (-5000));
    Run.eq ~show:show_v (D.bp_to_sql (-5000)) (Some "-0.5000");
    let half = Option.get (T.instant_parse "2026-11-09T12:00:00.500Z") in
    Run.eq ~show:show_ir (T.instant_of_sql (Some "2026-11-09 12:00:00.5+00")) (Ok half);
    Run.eq ~show:show_ir (T.instant_of_sql (Some "2026-11-09 14:00:00.5+02:00")) (Ok half);
    Run.eq ~show:show_ir (T.instant_of_sql (Some "2026-11-09 12:00:30.5+00:00:30")) (Ok half);
    Run.eq ~show:show_ir (T.instant_of_sql (Some "2026-11-09 11:59:30.5-00:00:30")) (Ok half);
    Run.eq ~show:show_ir (T.instant_of_sql (Some "2026-11-09T12:00:00.500Z")) (Ok half);
    Run.eq (is_error (T.instant_of_sql (Some "2026-11-09 12:00:00"))) true;
    Run.eq (is_error (T.instant_of_sql (Some "2026-11-09 12:00:00+00:00:60"))) true;
    Run.eq ~show:show_ir (T.instant_of_sql None) (Error "null");
    List.iter
      (fun us -> Run.eq ~show:show_ir (T.instant_of_sql (T.instant_to_sql us)) (Ok us))
      [ 0; half; half + 123456; -1; Option.get (T.instant_parse "9999-12-31T23:59:59.999999Z") ];
    let d = Option.get (T.date_parse "2026-11-09") in
    Run.eq ~show:show_v (T.date_to_sql d) (Some "2026-11-09");
    Run.eq ~show:show_ir (T.date_of_sql (Some "2026-11-09")) (Ok d);
    Run.eq (is_error (T.date_of_sql (Some "2026-02-30"))) true;
    Run.eq (is_error (T.date_of_sql None)) true;
    Run.eq (T.weekday_of_sql (Some "Mon")) (Ok T.Mon);
    Run.eq (is_error (T.weekday_of_sql (Some "mon"))) true;
    Run.eq ~show:show_v (T.weekday_to_sql T.Sun) (Some "Sun");
    Run.eq ~show:show_v (Nl_rt.Req.text_to_sql (Nl_rt.Req.of_string "x")) (Some "x"))
;

  (* a write's returning rows that fail to decode: the write took effect, so it is Unknown, never
     Refused (which Outcome defines as safe to retry) *)
  Run.register "sql-rt: exec decode failure is Unknown" (fun () ->
    let show = function
      | Nl_rt.Outcome.Done l -> "Done " ^ string_of_int (List.length l)
      | Refused _ -> "Refused"
      | Unknown (Nl_rt_sql.Failed (Nl_rt_sql.Decode (S.Null_column c))) -> "Unknown decode " ^ c
      | Unknown _ -> "Unknown other"
    in
    Run.eq ~show (Nl_rt_sql.returned (Ok [ 1; 2 ])) (Done [ 1; 2 ]);
    Run.eq ~show (Nl_rt_sql.returned (Error (S.Null_column "total"))) (Unknown (Nl_rt_sql.Failed (Nl_rt_sql.Decode (S.Null_column "total")))));

  (* a cleanup half runs under Eio.Cancel.protect, so a cancelled fiber still reaches the systhread
     (without it, Eio_unix.run_in_systhread refuses at submission and the ROLLBACK or close never runs). No server:
     this checks the mechanism the cleanup paths share, not a socket *)
  Run.register "sql-rt: cleanup runs in a cancelled fiber" (fun () ->
    let in_cancelled f =
      let ran = ref false in
      Eio_main.run (fun _ ->
          try
            Eio.Switch.run (fun sw ->
                Eio.Fiber.fork ~sw (fun () ->
                    try Eio.Fiber.await_cancel ()
                    with Eio.Cancel.Cancelled _ as e ->
                      (try f (fun () -> ran := true) with Eio.Cancel.Cancelled _ -> ());
                      raise e);
                Eio.Switch.fail sw (Failure "stop"))
          with Failure _ -> ());
      !ran
    in
    Run.eq (in_cancelled (fun g -> Eio_unix.run_in_systhread g)) false;
    Run.eq (in_cancelled (fun g -> Nl_rt_sql.protected_systhread ~label:"test" g)) true)
  ;
  (* the verb allow-list, never a fake 0 *)
  Run.register "sql-rt: count_of_tag" (fun () ->
    let c = Nl_rt_sql.count_of_tag in
    Run.eq ~show:show_io (c "INSERT 0 3") (Some 3);
    Run.eq ~show:show_io (c "UPDATE 0") (Some 0);
    Run.eq ~show:show_io (c "DELETE 12") (Some 12);
    Run.eq ~show:show_io (c "MERGE 2") (Some 2);
    List.iter (fun t -> Run.eq ~show:show_io (c t) None) [ "SELECT 1"; "CALL"; "CREATE TABLE"; ""; "UPDATE"; "UPDATE x"; "UPDATE -1"; "COPY 4" ]);
  (* an exclusion violation is a Conflict by its constraint name, as 23505 *)
  Run.register "sql-rt: 23P01 is Conflict through the conflict function" (fun () ->
    let r n : Pgx.Error_response.t =
      { code = "23P01"; severity = "ERROR"; message = "conflicting key value violates exclusion constraint"; custom = [ ('n', n) ] }
    in
    let conflicts = function "slot_excl" -> Some "slot_excl" | _ -> None in
    let show = function
      | Nl_rt_sql.Conflict c -> Printf.sprintf "Conflict %S" c
      | Failed (Query (a, _)) -> Printf.sprintf "Failed (Query (%S, _))" a
      | _ -> "other"
    in
    Run.eq ~show (Nl_rt_sql.write_error_of_response conflicts (r "slot_excl")) (Conflict "slot_excl");
    Run.eq ~show:Fun.id (show (Nl_rt_sql.write_error_of_response conflicts (r "other_excl"))) "Failed (Query (\"23P01\", _))");
  (* Sql.config-of's pure core over a stub lookup; the process
     environment is never read and nothing connects *)
  let module D = Nl_rt.Deploy in
  let show_cr = function Ok _ -> "Ok" | Error e -> "Error " ^ Format.asprintf "%a" D.pp_error e in
  let pw v name = if name = "SHOP_DB_PASSWORD" then v else None in
  let never name = failwith ("config_of_with read " ^ name) in
  let dev = D.dev_settings ~host:"dev.local" ~port:5432 ~database:"shop" ~user:"shop" ~password_env:"SHOP_DB_PASSWORD" in
  let test = D.test_settings ~host:"test.local" ~port:5433 ~database:"shop_test" ~user:"tester" ~password_env:"SHOP_DB_PASSWORD" in
  let prod = D.prod_settings ~host:"db.example" ~port:5434 ~database:"shop" ~user:"shop" ~password_env:"SHOP_DB_PASSWORD" in
  let c ?(under_test = false) getenv s = show_cr (Nl_rt_sql.config_of_with ~getenv ~under_test s) in
  Run.register "sql-rt: config_of_with a no-<env> entry is Unavailable before any read" (fun () ->
    Run.eq ~show:Fun.id (c never D.no_prod) "Error (Unavailable \"prod\")";
    Run.eq ~show:Fun.id (c ~under_test:true never D.no_test) "Error (Unavailable \"test\")";
    Run.eq ~show:Fun.id (c ~under_test:true never D.no_prod) "Error (Unavailable \"prod\")");
  Run.register "sql-rt: config_of_with under the test mark only test is accepted" (fun () ->
    Run.eq ~show:Fun.id (c ~under_test:true never prod) "Error (Under-test \"prod\")";
    Run.eq ~show:Fun.id (c ~under_test:true never dev) "Error (Under-test \"dev\")";
    Run.eq ~show:Fun.id (c ~under_test:true (pw (Some "pw")) test) "Ok";
    Run.eq ~show:Fun.id (c (pw (Some "pw")) prod) "Ok");
  Run.register "sql-rt: config_of_with an unset or empty password variable is Password-unset" (fun () ->
    Run.eq ~show:Fun.id (c (pw None) dev) "Error (Password-unset \"SHOP_DB_PASSWORD\")";
    Run.eq ~show:Fun.id (c (pw (Some "")) dev) "Error (Password-unset \"SHOP_DB_PASSWORD\")";
    Run.eq ~show:Fun.id (c ~under_test:true (pw None) test) "Error (Password-unset \"SHOP_DB_PASSWORD\")");
  Run.register "sql-rt: config_of_with builds make_config from the settings' fields" (fun () ->
    let asked = ref [] in
    let getenv n = asked := n :: !asked; pw (Some "s3cret") n in
    (match Nl_rt_sql.config_of_with ~getenv ~under_test:false dev with
    | Ok cfg ->
        Run.eq
          (cfg
          = Nl_rt_sql.make_config ~host:"dev.local" ~port:5432 ~user:"shop" ~password:(Nl_rt.Secret.of_string "s3cret")
              ~database:"shop")
          true;
        Run.eq
          (cfg
          = Nl_rt_sql.make_config ~host:"dev.local" ~port:5432 ~user:"shop" ~password:(Nl_rt.Secret.of_string "other")
              ~database:"shop")
          false
    | Error _ -> failwith "not Ok");
    Run.eq ~show:(String.concat ",") !asked [ "SHOP_DB_PASSWORD" ];
    (* the password never reaches an error text *)
    let has t sub =
      let n = String.length sub in
      let rec go i = i + n <= String.length t && (String.sub t i n = sub || go (i + 1)) in
      go 0
    in
    List.iter
      (fun s ->
        let t = c ~under_test:true (pw (Some "s3cret")) s in
        Run.eq ~show:Fun.id (if has t "s3cret" then "leaked" else "clean") "clean")
      [ prod; dev; D.no_dev ])
