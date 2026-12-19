(* Nl_rt_mssql over the scripted fake server (Tds_fake, a Unix.socketpair; no
   TCP, no database), and the pure half Nl_rt_mssql_values (no server at all). *)
module M = Nl_rt_mssql
module V = Nl_rt_mssql_values
module S = Nl_rt.Sql
module F = Tds_fake
module P = Nl_rt_tds.Tds_packet
module B = Nl_rt_tds.Tds_buf
module Ty = Nl_rt_tds.Tds_types
module O = Nl_rt.Outcome

(* ---------- printing ---------- *)

let show_err = function
  | M.Connection m -> Printf.sprintf "Connection %S" m
  | M.Query (c, m) -> Printf.sprintf "Query (%S, %S)" c m
  | M.Decode (S.Missing_column c) -> Printf.sprintf "Decode (Missing_column %S)" c
  | M.Decode (S.Null_column c) -> Printf.sprintf "Decode (Null_column %S)" c
  | M.Decode (S.Bad_column (c, v)) -> Printf.sprintf "Decode (Bad_column (%S, %S))" c v

let show_we show_c = function
  | M.Conflict c -> "Conflict " ^ show_c c
  | M.Check n -> Printf.sprintf "Check %S" n
  | M.Foreign_key n -> Printf.sprintf "Foreign_key %S" n
  | M.Not_null n -> Printf.sprintf "Not_null %S" n
  | M.Failed e -> "Failed (" ^ show_err e ^ ")"

let show_out show_a show_e = function
  | O.Done a -> "Done " ^ show_a a
  | O.Refused e -> "Refused (" ^ show_e e ^ ")"
  | O.Unknown e -> "Unknown (" ^ show_e e ^ ")"

let show_res show_a = function Ok a -> "Ok " ^ show_a a | Error e -> "Error (" ^ show_err e ^ ")"

type conflict = Dup_name

let conflicts = function "UQ_t_name" -> Some Dup_name | _ -> None
let show_c Dup_name = "Dup_name"
let show_int = string_of_int
let show_we_c = show_we show_c
let show_tx show_e = function M.Rolled_back e -> "Rolled_back " ^ show_e e | M.Tx_failed e -> "Tx_failed (" ^ show_err e ^ ")"

(* ---------- queries ---------- *)

type p = { id : int; name : string }

let enc x = [ ("id", S.of_int x.id); ("name", S.of_string x.name) ]

(* field order (the deriver's): name before id, while the text names id first (@p1) *)
let ptypes = [ ("name", S.Nvarchar None); ("id", S.Int S.I8) ]

let column row c f =
  match S.column_opt row c with
  | None -> Error (S.Missing_column c)
  | Some v -> ( match f v with Some x -> Ok x | None -> Error (S.Bad_column (c, Option.value v ~default:"NULL")))

let dec row =
  match column row "id" S.to_int_opt with
  | Error e -> Error e
  | Ok id -> Result.map (fun n -> (id, n)) (column row "name" (fun v -> Some (S.to_string_opt v)))

let show_rows l = "[" ^ String.concat "; " (List.map (fun (i, n) -> Printf.sprintf "(%d, %s)" i (Option.value n ~default:"NULL")) l) ^ "]"
let read_q = S.mssql_read_query "select id, name from t where id > @id and name <> @name" enc ptypes dec
let write_q = S.mssql_write_query "insert into t (id, name) values (@id, @name)" enc ptypes S.no_rows conflicts
let out_q = S.mssql_write_query "update t set name = @name output inserted.id, inserted.name where id = @id" enc ptypes dec conflicts
let batch_q = S.mssql_batch_query "declare @n int; insert into t (id, name) values (@id, @name); set @n = 1" enc ptypes S.no_rows conflicts
let one = { id = 7; name = "x" }

(* ---------- the fake's view of a request ---------- *)

(* a SQLBatch: ALL_HEADERS (22 bytes, 2.2.5.3) then the UTF-16LE text *)
let batch_text (m : F.msg) =
  if m.ptype = P.Sql_batch && String.length m.payload >= 22 then Some (B.utf8_of_utf16le (String.sub m.payload 22 (String.length m.payload - 22)))
  else None

let is_batch t (m : F.msg) = batch_text m = Some t

(* the transaction descriptor of ALL_HEADERS: TotalLength u32, HeaderLength u32, HeaderType u16, then the u64 *)
let descriptor (m : F.msg) = String.get_int64_le m.payload 10
let has_sub hay needle =
  let n = String.length needle and h = String.length hay in
  let rec go i = i + n <= h && (String.sub hay i n = needle || go (i + 1)) in
  go 0

(* an RPC whose payload carries [s] as UTF-16LE (the statement and the @params declaration are nvarchar PLP) *)
let rpc_with ss (m : F.msg) = m.ptype = P.Rpc && List.for_all (fun s -> has_sub m.payload (B.utf16le_of_utf8 s)) ss
let reset_bit (m : F.msg) = m.status land P.reset_bit <> 0
let is ptype (m : F.msg) = m.ptype = ptype
let prelogin_enc (m : F.msg) = match Nl_rt_tds.Tds_prelogin.decode m.payload with Ok r -> Some r.encryption | Error _ -> None
let envchange_commit d = F.envchange 9 "\x00" ("\x08" ^ F.u64 d)
let envchange_rollback d = F.envchange 10 "\x00" ("\x08" ^ F.u64 d)

let set_up = [ F.Expect ("set batch", is_batch M.set_batch); F.Reply (P.Reply, F.done_ ()) ]

let clear_login =
  [ F.Expect ("prelogin NOT_SUP", fun m -> is P.Prelogin m && prelogin_enc m = Some `Not_sup); F.Reply (P.Reply, F.prelogin ~encryption:`Not_sup);
    F.Expect ("login7", is P.Login7); F.Reply (P.Reply, F.login_reply ()) ]
  @ set_up

let rows3 =
  F.colmetadata [ F.Int_col "id"; F.Nvarchar_col "name" ]
  ^ F.row [ F.int_val (Some 1); F.nvarchar_val (Some "a") ]
  ^ F.row [ F.int_val (Some 2); F.nvarchar_val None ]
  ^ F.row [ F.int_val (Some 3); F.nvarchar_val (Some "\xC3\xBC") ]
  ^ F.done_ ~count:3L ()

let decl = "@p1 bigint,@p2 nvarchar(max)"

let env_of env = ((Eio.Stdenv.net env :> Nl_rt_eio.net), (Eio.Stdenv.clock env :> Nl_rt_eio.clock))

let cfg ?(tls = M.Off) () = M.make_config ~host:"fake" ~port:1433 ~user:"u" ~password:"p" ~database:"nl" ~tls ~trust:M.Trust_any

(* one connection over the socketpair; the switch closes it when [body] returns, which the fake reads as EOF *)
let with_fake ?(cfg = cfg ()) ?(read_only = false) script body =
  F.run script (fun fd ->
      Eio_main.run (fun env ->
          Eio.Switch.run (fun sw ->
              let net, clock = env_of env in
              body (M.connect_via ~read_only sw net clock (fun () -> Nl_rt_tds.Tds_conn.Fd fd) cfg))))

let ok = function Ok c -> c | Error e -> failwith (show_err e)
let with_conn ?cfg script body = with_fake ?cfg script (fun r -> body (ok r))

let error_reply ?(cls = 14) number text = F.error ~cls ~number ~text () ^ F.done_ ~status:F.done_error ()

(* the @stmt and @params values of an sp_executesql RPC as the fake reads them: after ALL_HEADERS (22),
   ProcIDSwitch + ProcID (4) and OptionFlags (2), each is an unnamed nvarchar(max) parameter: name length 0,
   StatusFlags, TYPE_INFO (0xE7, 0xFFFF, 5 collation bytes), then PLP (u64 length, u32-prefixed chunks, u32 0) *)
let rpc_texts (m : F.msg) =
  let c = B.cursor ~pos:28 m.payload in
  let plp () =
    ignore (B.r_u8 c);
    ignore (B.r_u8 c);
    ignore (B.r_u8 c);
    ignore (B.r_u16 c);
    ignore (B.r_bytes c 5);
    ignore (B.r_u64 c);
    let b = Buffer.create 64 in
    let rec go () = match B.r_u32 c with 0 -> () | n -> Buffer.add_string b (B.r_bytes c n); go () in
    go ();
    B.utf8_of_utf16le (Buffer.contents b)
  in
  let stmt = plp () in
  (stmt, plp ())

(* Mssql.config-of's pure core over a stub lookup; the process
   environment is never read and nothing connects *)
let deploy () =
  let module D = Nl_rt.Deploy in
  let show_cr = function Ok _ -> "Ok" | Error e -> "Error " ^ Format.asprintf "%a" D.pp_error e in
  let pw v name = if name = "SHOP_DB_PASSWORD" then v else None in
  let never name = failwith ("config_of_with read " ^ name) in
  let dev = D.dev_settings ~host:"dev.local" ~port:1433 ~database:"shop" ~user:"shop" ~password_env:"SHOP_DB_PASSWORD" in
  let test = D.test_settings ~host:"test.local" ~port:1434 ~database:"shop_test" ~user:"tester" ~password_env:"SHOP_DB_PASSWORD" in
  let prod = D.prod_settings ~host:"db.example" ~port:1435 ~database:"shop" ~user:"shop" ~password_env:"SHOP_DB_PASSWORD" in
  let c ?(under_test = false) getenv s = show_cr (M.config_of_with ~getenv ~under_test ~tls:M.Required ~trust:M.Ca_bundle s) in
  Run.register "mssql-rt: config_of_with a no-<env> entry is Unavailable before any read" (fun () ->
    Run.eq ~show:Fun.id (c never D.no_prod) "Error (Unavailable \"prod\")";
    Run.eq ~show:Fun.id (c ~under_test:true never D.no_test) "Error (Unavailable \"test\")";
    Run.eq ~show:Fun.id (c ~under_test:true never D.no_prod) "Error (Unavailable \"prod\")");
  Run.register "mssql-rt: config_of_with under the test mark only test is accepted" (fun () ->
    Run.eq ~show:Fun.id (c ~under_test:true never prod) "Error (Under-test \"prod\")";
    Run.eq ~show:Fun.id (c ~under_test:true never dev) "Error (Under-test \"dev\")";
    Run.eq ~show:Fun.id (c ~under_test:true (pw (Some "pw")) test) "Ok";
    Run.eq ~show:Fun.id (c (pw (Some "pw")) prod) "Ok");
  Run.register "mssql-rt: config_of_with an unset or empty password variable is Password-unset" (fun () ->
    Run.eq ~show:Fun.id (c (pw None) dev) "Error (Password-unset \"SHOP_DB_PASSWORD\")";
    Run.eq ~show:Fun.id (c (pw (Some "")) dev) "Error (Password-unset \"SHOP_DB_PASSWORD\")");
  Run.register "mssql-rt: config_of_with builds make_config with tls and trust passed through" (fun () ->
    let built tls trust =
      match M.config_of_with ~getenv:(pw (Some "s3cret")) ~under_test:false ~tls ~trust dev with
      | Ok cfg -> cfg
      | Error _ -> failwith "not Ok"
    in
    let expect tls trust =
      M.make_config ~host:"dev.local" ~port:1433 ~user:"shop" ~password:(Nl_rt.Secret.of_string "s3cret") ~database:"shop"
        ~tls ~trust
    in
    Run.eq (built M.Required M.Ca_bundle = expect M.Required M.Ca_bundle) true;
    Run.eq (built M.Login_only (M.Fingerprint "ab:cd") = expect M.Login_only (M.Fingerprint "ab:cd")) true;
    Run.eq (built M.Off M.Trust_any = expect M.Required M.Trust_any) false;
    Run.eq (built M.Required M.Trust_any = expect M.Required M.Ca_bundle) false)

let rt () =
  (* Nl_rt.Sql.declare_params of the names-order list is the reference; the wire must agree *)
  Run.register "mssql-rt: the wire @params declaration is declare_params of the names-order list" (fun () ->
    let reference =
      match S.declare_params (List.map (fun n -> (n, List.assoc n ptypes)) (S.param_names read_q)) with Ok d -> d | Error e -> failwith e
    in
    Run.eq ~show:Fun.id reference decl;
    let seen = ref None in
    with_conn
      (clear_login @ [ F.Expect ("rpc", fun m -> seen := Some (rpc_texts m); is P.Rpc m); F.Reply (P.Reply, rows3) ])
      (fun c -> ignore (M.fetch c read_q one));
    match !seen with
    | Some (stmt, params) ->
        Run.eq ~show:Fun.id stmt (S.text_of read_q);
        Run.eq ~show:Fun.id params reference
    | None -> failwith "no rpc");
  Run.register "mssql-rt: clear login, the SET batch, fetch decodes rows through the query's decoder" (fun () ->
    with_conn
      (clear_login @ [ F.Expect ("rpc @p1 bigint, @p2 nvarchar(max)", rpc_with [ "where id > @p1 and name <> @p2"; decl ]); F.Reply (P.Reply, rows3) ])
      (fun c ->
        Run.eq ~show:(show_res show_rows) (M.fetch c read_q one) (Ok [ (1, Some "a"); (2, None); (3, Some "\xC3\xBC") ]);
        Run.eq (M.broken c) false));
  Run.register "mssql-rt: fetch-first and a decode error" (fun () ->
    let bad = S.mssql_read_query "select id from t where id > @id and name <> @name" enc ptypes (fun row -> column row "nope" S.to_int_opt) in
    with_conn
      (clear_login @ [ F.Expect ("rpc", is P.Rpc); F.Reply (P.Reply, rows3); F.Expect ("rpc", is P.Rpc); F.Reply (P.Reply, rows3) ])
      (fun c ->
        Run.eq ~show:(show_res (function Some (i, _) -> string_of_int i | None -> "None")) (M.fetch_first c read_q one) (Ok (Some (1, Some "a")));
        Run.eq ~show:(show_res (fun l -> string_of_int (List.length l))) (M.fetch c bad one) (Error (M.Decode (S.Missing_column "nope")))));
  (* a read batch over RPC sp_executesql on a read-only connection: DONEINPROC (count 1)
     for the assignment select, COLMETADATA, ROW*, DONEINPROC (count 3), DONEPROC; one RPC, no transaction *)
  Run.register "mssql-rt: read-batch-query on a read-only connection, DONEINPROC then rows then DONEPROC" (fun () ->
    let text = "declare @c int\nselect @c = id from t where id > @id\nselect id, name from t where id > @c and name <> @name" in
    let rb = S.mssql_read_batch_query text enc ptypes dec in
    Run.eq ~show:(String.concat ",") (S.param_names rb) [ "id"; "name" ];
    let reply =
      F.done_ ~token:'\xFF' ~count:1L ()
      ^ F.colmetadata [ F.Int_col "id"; F.Nvarchar_col "name" ]
      ^ F.row [ F.int_val (Some 1); F.nvarchar_val (Some "a") ]
      ^ F.row [ F.int_val (Some 2); F.nvarchar_val None ]
      ^ F.row [ F.int_val (Some 3); F.nvarchar_val (Some "\xC3\xBC") ]
      ^ F.done_ ~token:'\xFF' ~count:3L () ^ F.done_ ~token:'\xFE' ()
    in
    let ro (m : F.msg) = is P.Login7 m && Char.code m.payload.[26] land 0x20 <> 0 in
    with_fake ~read_only:true
      ([ F.Expect ("prelogin", is P.Prelogin); F.Reply (P.Reply, F.prelogin ~encryption:`Not_sup); F.Expect ("login7 read-only", ro);
         F.Reply (P.Reply, F.login_reply ()) ]
      @ set_up
      @ [ F.Expect ("one rpc, the batch text", rpc_with [ "declare @c int"; "where id > @p1"; "name <> @p2" ]); F.Reply (P.Reply, reply) ])
      (fun r ->
        let c = ok r in
        Run.eq ~show:(show_res show_rows) (M.fetch c rb one) (Ok [ (1, Some "a"); (2, None); (3, Some "\xC3\xBC") ]);
        Run.eq (M.broken c) false));
  Run.register "mssql-rt: login Required + Trust_any (TLS inside PRELOGIN), the SET batch encrypted" (fun () ->
    with_conn ~cfg:(cfg ~tls:M.Required ())
      ([ F.Expect ("prelogin ON", fun m -> prelogin_enc m = Some `On); F.Reply (P.Reply, F.prelogin ~encryption:`On); F.Tls_handshake `Full;
         F.Expect ("login7 (decrypted)", is P.Login7); F.Reply (P.Reply, F.login_reply ()) ]
      @ set_up
      @ [ F.Expect ("rpc (decrypted)", is P.Rpc); F.Reply (P.Reply, F.done_ ~count:1L ()) ])
      (fun c -> Run.eq ~show:(show_out show_int show_we_c) (M.exec_count c write_q one) (O.Done 1)));
  Run.register "mssql-rt: read-only intent in LOGIN7, a refused login is Connection" (fun () ->
    (* LOGIN7 TypeFlags (offset 26 of the payload) bit 5 fReadOnlyIntent *)
    let ro (m : F.msg) = is P.Login7 m && Char.code m.payload.[26] land 0x20 <> 0 in
    with_fake ~read_only:true
      [ F.Expect ("prelogin", is P.Prelogin); F.Reply (P.Reply, F.prelogin ~encryption:`Not_sup); F.Expect ("login7 read-only", ro);
        F.Reply (P.Reply, F.error ~number:18456 ~text:"Login failed for user 'u'." () ^ F.done_ ~status:F.done_error ()); F.Wait_eof ]
      (fun r -> Run.eq ~show:(show_res (fun _ -> "conn")) r (Error (M.Connection "18456: Login failed for user 'u'"))));
  Run.register "mssql-rt: Strict is not supported, nothing opened" (fun () ->
    Eio_main.run (fun env ->
        Eio.Switch.run (fun sw ->
            let net, clock = env_of env in
            let r = M.connect_via ~read_only:false sw net clock (fun () -> failwith "transport opened") (cfg ~tls:M.Strict ()) in
            Run.eq ~show:(show_res (fun _ -> "conn")) r (Error (M.Connection "TDS 8 strict mode is not supported")))));
  Run.register "mssql-rt: a placeholder with no type is refused before anything is sent" (fun () ->
    let q = S.mssql_read_query "select id, name from t where id > @id and name <> @name" enc [ ("id", S.Int S.I8) ] dec in
    let untyped = { q with ptypes = None } in
    let unsupported = S.mssql_read_query "select id, name from t where id > @id and name <> @name" enc [ ("id", S.Int S.I8); ("name", S.Unsupported "geo") ] dec in
    with_conn (clear_login @ [ F.Wait_eof ]) (fun c ->
        Run.eq ~show:(show_res show_rows) (M.fetch c q one) (Error (M.Decode (S.Bad_column ("name", "no parameter type"))));
        Run.eq ~show:(show_res show_rows) (M.fetch c untyped one) (Error (M.Decode (S.Bad_column ("id", "no parameter type"))));
        (match M.fetch c unsupported one with
         | Error (M.Decode (S.Bad_column ("name", m))) -> Run.eq ~show:Fun.id m "unsupported type geo"
         | r -> failwith (show_res show_rows r));
        let wq = { write_q with ptypes = Some [ ("id", S.Int S.I8) ] } in
        Run.eq ~show:(show_out (fun _ -> "rows") show_we_c) (M.exec c wq one) (O.Refused (M.Failed (M.Decode (S.Bad_column ("name", "no parameter type")))))));
  (* the runtime is case-exact, which the compile-time rule sql/param-case relies on:
     @GID and @gid are two parameters, and a name is found in the sqltype list and the encoder's list only as spelled *)
  Run.register "mssql-rt: placeholder names are case-exact" (fun () ->
    let q = S.mssql_read_query "select 1 name where @GID = @gid" (fun () -> [ ("gid", Some "1"); ("GID", Some "2") ]) [ ("gid", S.Int S.I4); ("GID", S.Int S.I4) ] S.no_rows in
    Run.eq ~show:(String.concat ",") (S.param_names q) [ "GID"; "gid" ];
    Run.eq ~show:Fun.id q.text "select 1 name where @p1 = @p2";
    let typed_lc = S.mssql_read_query "select id, name from t where id > @ID and name <> @name" enc [ ("id", S.Int S.I8); ("name", S.Nvarchar None) ] dec in
    let valued_lc = S.mssql_read_query "select id, name from t where id > @ID and name <> @name" enc [ ("ID", S.Int S.I8); ("name", S.Nvarchar None) ] dec in
    with_conn (clear_login @ [ F.Wait_eof ]) (fun c ->
        Run.eq ~show:(show_res show_rows) (M.fetch c typed_lc one) (Error (M.Decode (S.Bad_column ("ID", "no parameter type"))));
        Run.eq ~show:(show_res show_rows) (M.fetch c valued_lc one) (Error (M.Query ("nl/param", "no value for @ID")))));
  Run.register "mssql-rt: '' in an Int I8 field is an encode refusal, nothing sent" (fun () ->
    let sq = S.mssql_write_query "update t set a = 1 where id = @id" (fun () -> [ ("id", Some "") ]) [ ("id", S.Int S.I8) ] S.no_rows conflicts in
    let missing = S.mssql_write_query "update t set a = 1 where id = @id" (fun () -> []) [ ("id", S.Int S.I8) ] S.no_rows conflicts in
    with_conn (clear_login @ [ F.Wait_eof ]) (fun c ->
        Run.eq ~show:(show_out (fun _ -> "rows") show_we_c) (M.exec c sq ()) (O.Refused (M.Failed (M.Decode (S.Bad_column ("id", "not an integer")))));
        Run.eq ~show:(show_out show_int show_we_c) (M.exec_count c sq ()) (O.Refused (M.Failed (M.Decode (S.Bad_column ("id", "not an integer")))));
        Run.eq ~show:(show_out (fun _ -> "rows") show_we_c) (M.exec c missing ()) (O.Refused (M.Failed (M.Query ("nl/param", "no value for @id"))));
        (* a CP1252 miss is a refusal naming the parameter, never a silent '?' *)
        let vq = S.mssql_write_query "update t set a = @v" (fun () -> [ ("v", Some "\xC4\x81") ]) [ ("v", S.Varchar None) ] S.no_rows conflicts in
        (match M.exec c vq () with
         | O.Refused (M.Failed (M.Decode (S.Bad_column ("v", m)))) -> Run.contains m "CP1252"
         | o -> failwith (show_out (fun _ -> "rows") show_we_c o))));
  Run.register "mssql-rt: exec 2627 with the English template is Refused (Conflict)" (fun () ->
    let uq = "Violation of UNIQUE KEY constraint 'UQ_t_name'. Cannot insert duplicate key in object 'dbo.t'. The duplicate key value is (x)." in
    let pk = "Violation of PRIMARY KEY constraint 'PK_t'. Cannot insert duplicate key in object 'dbo.t'. The duplicate key value is (7)." in
    with_conn
      (clear_login
      @ [ F.Expect ("rpc", rpc_with [ "insert into t (id, name) values (@p1, @p2)"; decl ]); F.Reply (P.Reply, error_reply 2627 uq);
          F.Expect ("rpc", is P.Rpc); F.Reply (P.Reply, error_reply 2627 pk) ])
      (fun c ->
        Run.eq ~show:(show_out (fun _ -> "rows") show_we_c) (M.exec c write_q one) (O.Refused (M.Conflict Dup_name));
        (match M.exec c write_q one with
         | O.Refused (M.Failed (M.Query ("2627", m))) ->
             Run.contains m "PK_t";
             if String.ends_with ~suffix:"." m then failwith ("trailing period: " ^ m)
         | r -> failwith (show_out (fun _ -> "rows") show_we_c r));
        Run.eq (M.broken c) false));
  Run.register "mssql-rt: exec-count is the DONE count; none is Unknown" (fun () ->
    with_conn
      (clear_login
      @ [ F.Expect ("rpc", is P.Rpc); F.Reply (P.Reply, F.done_ ~token:'\xFF' ~count:9L () ^ F.done_ ~count:3L ()); F.Expect ("rpc", is P.Rpc);
          F.Reply (P.Reply, F.done_ ()); F.Expect ("rpc", is P.Rpc); F.Reply (P.Reply, F.done_ ~count:2L ()) ])
      (fun c ->
        Run.eq ~show:(show_out show_int show_we_c) (M.exec_count c write_q one) (O.Done 3);
        Run.eq ~show:(show_out show_int show_we_c) (M.exec_count c write_q one) (O.Unknown (M.Failed (M.Query ("count", "no DONE_COUNT"))));
        Run.eq ~show:(show_out (fun l -> string_of_int (List.length l)) show_we_c) (M.exec c write_q one) (O.Done [])));
  Run.register "mssql-rt: exec output rows decode; a bad one is Unknown" (fun () ->
    let bad = S.mssql_write_query "update t set name = @name output inserted.id where id = @id" enc ptypes (fun row -> column row "nope" S.to_int_opt) conflicts in
    with_conn
      (clear_login @ [ F.Expect ("rpc", is P.Rpc); F.Reply (P.Reply, rows3); F.Expect ("rpc", is P.Rpc); F.Reply (P.Reply, rows3) ])
      (fun c ->
        Run.eq ~show:(show_out show_rows show_we_c) (M.exec c out_q one) (O.Done [ (1, Some "a"); (2, None); (3, Some "\xC3\xBC") ]);
        Run.eq ~show:(show_out (fun l -> string_of_int (List.length l)) show_we_c) (M.exec c bad one) (O.Unknown (M.Failed (M.Decode (S.Missing_column "nope"))))));
  Run.register "mssql-rt: batch-query runs in an implicit transaction: committed, and a mid-batch error rolls back" (fun () ->
    with_conn
      (clear_login
      @ [ F.Expect ("begin tran", is_batch "begin tran"); F.Reply (P.Reply, F.envchange_begin_tx 5L ^ F.done_ ());
          F.Expect ("rpc in tx 5", fun m -> rpc_with [ "declare @n int; insert into t (id, name) values (@p1, @p2); set @n = 1" ] m && descriptor m = 5L);
          F.Reply (P.Reply, F.done_ ~token:'\xFF' ~count:1L () ^ F.done_ ());
          F.Expect ("commit in tx 5", fun m -> is_batch "commit" m && descriptor m = 5L); F.Reply (P.Reply, envchange_commit 5L ^ F.done_ ());
          (* second: XACT_ABORT ended the transaction with the error; the driver rolls back to be sure, never commits *)
          F.Expect ("begin tran", is_batch "begin tran"); F.Reply (P.Reply, F.envchange_begin_tx 6L ^ F.done_ ());
          F.Expect ("rpc in tx 6", fun m -> is P.Rpc m && descriptor m = 6L);
          F.Reply
            ( P.Reply,
              F.done_ ~token:'\xFF' ~count:1L ()
              ^ F.error ~number:547 ~text:"The INSERT statement conflicted with the CHECK constraint \"CK_t_id\". The conflict occurred in database \"nl\", table \"dbo.t\", column 'id'." ()
              ^ envchange_rollback 6L ^ F.done_ ~status:F.done_error () );
          F.Expect ("rollback, autocommit", fun m -> is_batch "if @@trancount > 0 rollback" m && descriptor m = 0L); F.Reply (P.Reply, F.done_ ());
          F.Wait_eof ])
      (fun c ->
        Run.eq ~show:(show_out show_int show_we_c) (M.exec_count c batch_q one) (O.Done 1);
        Run.eq ~show:(show_out (fun _ -> "rows") show_we_c) (M.exec c batch_q one) (O.Refused (M.Check "CK_t_id"))));
  Run.register "mssql-rt: two result sets are Unknown for exec and an error for fetch" (fun () ->
    let two =
      F.colmetadata [ F.Int_col "id" ] ^ F.row [ F.int_val (Some 1) ] ^ F.done_ ~status:F.done_more ~count:1L ()
      ^ F.colmetadata [ F.Int_col "b" ] ^ F.row [ F.int_val (Some 2) ] ^ F.done_ ~count:1L ()
    in
    with_conn
      (clear_login @ [ F.Expect ("rpc", is P.Rpc); F.Reply (P.Reply, two); F.Expect ("rpc", is P.Rpc); F.Reply (P.Reply, two) ])
      (fun c ->
        Run.eq ~show:(show_out (fun _ -> "rows") show_we_c) (M.exec c out_q one) (O.Unknown (M.Failed (M.Query ("result-sets", "2"))));
        Run.eq ~show:(show_res (fun _ -> "rows")) (M.fetch c read_q one) (Error (M.Query ("result-sets", "2")))));
  (* a read-flat-query's rows are every set's, each row built from its own
     set's columns, through one sum decoder; a non-flat query with two sets is still the result-sets refusal *)
  Run.register "mssql-rt: read-flat-query fetch builds each row from its own set, in arrival order" (fun () ->
    let flat_dec row =
      match S.column_opt row "error" with
      | Some (Some e) -> Ok (`Error_row e)
      | Some None -> Error (S.Null_column "error")
      | None -> Result.map (fun x -> `Data x) (dec row)
    in
    let show_flat l =
      String.concat "; " (List.map (function `Error_row e -> "Error-row " ^ e | `Data (i, n) -> Printf.sprintf "Data (%d, %s)" i (Option.value n ~default:"NULL")) l)
    in
    let text = "if @id is null select N'no such id' as error else select id, name from t where id > @id and name <> @name" in
    let fq = S.mssql_read_flat_query text enc ptypes flat_dec in
    let two_shapes =
      F.colmetadata [ F.Nvarchar_col "error" ] ^ F.row [ F.nvarchar_val (Some "e") ] ^ F.done_ ~token:'\xFF' ~count:1L ()
      ^ F.colmetadata [ F.Int_col "id"; F.Nvarchar_col "name" ] ^ F.row [ F.int_val (Some 1); F.nvarchar_val (Some "a") ]
      ^ F.row [ F.int_val (Some 2); F.nvarchar_val None ] ^ F.done_ ~token:'\xFF' ~count:2L () ^ F.done_ ~token:'\xFE' ()
    in
    let second_arm = F.done_ ~token:'\xFF' () ^ rows3 in
    let empty_first = F.colmetadata [ F.Nvarchar_col "error" ] ^ F.done_ ~token:'\xFF' ~count:0L () ^ rows3 in
    with_conn
      (clear_login
      @ [ F.Expect ("rpc, the flat text", rpc_with [ "if @p1 is null"; "name <> @p2" ]); F.Reply (P.Reply, two_shapes);
          F.Expect ("rpc", is P.Rpc); F.Reply (P.Reply, second_arm); F.Expect ("rpc", is P.Rpc); F.Reply (P.Reply, empty_first);
          F.Expect ("rpc", is P.Rpc); F.Reply (P.Reply, two_shapes); F.Expect ("rpc", is P.Rpc); F.Reply (P.Reply, two_shapes) ])
      (fun c ->
        Run.eq ~show:(show_res show_flat) (M.fetch c fq one) (Ok [ `Error_row "e"; `Data (1, Some "a"); `Data (2, None) ]);
        Run.eq ~show:(show_res show_flat) (M.fetch c fq one) (Ok [ `Data (1, Some "a"); `Data (2, None); `Data (3, Some "\xC3\xBC") ]);
        Run.eq ~show:(show_res show_flat) (M.fetch c fq one) (Ok [ `Data (1, Some "a"); `Data (2, None); `Data (3, Some "\xC3\xBC") ]);
        Run.eq ~show:(show_res (function Some x -> show_flat [ x ] | None -> "None")) (M.fetch_first c fq one) (Ok (Some (`Error_row "e")));
        (* the non-flat read batch over the same reply: still refused *)
        let rb = S.mssql_read_batch_query "select id, name from t where id > @id and name <> @name" enc ptypes dec in
        Run.eq ~show:(show_res show_rows) (M.fetch c rb one) (Error (M.Query ("result-sets", "2")));
        Run.eq (M.broken c) false));
  Run.register "mssql-rt: read-flat-query, a row no arm accepts is Decode" (fun () ->
    let fq = S.mssql_read_flat_query "select 1 as a; select id, name from t where id > @id and name <> @name" enc ptypes dec in
    let reply = F.colmetadata [ F.Int_col "a" ] ^ F.row [ F.int_val (Some 1) ] ^ F.done_ ~token:'\xFF' ~count:1L () ^ rows3 in
    with_conn
      (clear_login @ [ F.Expect ("rpc", is P.Rpc); F.Reply (P.Reply, reply) ])
      (fun c -> Run.eq ~show:(show_res show_rows) (M.fetch c fq one) (Error (M.Decode (S.Missing_column "id")))));
  Run.register "mssql-rt: transaction commits with the ENVCHANGE 8 descriptor in ALL_HEADERS" (fun () ->
    with_conn
      (clear_login
      @ [ F.Expect ("begin tran", fun m -> is_batch "begin tran" m && descriptor m = 0L); F.Reply (P.Reply, F.envchange_begin_tx 7L ^ F.done_ ());
          F.Expect ("rpc in tx 7", fun m -> is P.Rpc m && descriptor m = 7L); F.Reply (P.Reply, F.done_ ~count:1L ());
          F.Expect ("batch-query in tx 7, no implicit begin", fun m -> is P.Rpc m && descriptor m = 7L); F.Reply (P.Reply, F.done_ ());
          F.Expect ("commit in tx 7", fun m -> is_batch "commit" m && descriptor m = 7L); F.Reply (P.Reply, envchange_commit 7L ^ F.done_ ());
          F.Expect ("autocommit after", fun m -> is P.Rpc m && descriptor m = 0L); F.Reply (P.Reply, F.done_ ~count:1L ()) ])
      (fun c ->
        let r =
          M.transaction c (fun t ->
              match (M.exec_count t write_q one, M.exec t batch_q one) with
              | O.Done n, O.Done _ -> (
                  match M.transaction t (fun _ -> Ok ()) with
                  | O.Refused (M.Tx_failed (M.Query ("nl/nested", _))) -> Ok n
                  | _ -> Error "nested accepted")
              | _ -> Error "exec")
        in
        Run.eq ~show:(show_out show_int (show_tx Fun.id)) r (O.Done 1);
        Run.eq ~show:(show_out show_int show_we_c) (M.exec_count c write_q one) (O.Done 1)));
  Run.register "mssql-rt: transaction rollback on Error, and on Ok after an aborting error" (fun () ->
    with_conn
      (clear_login
      @ [ F.Expect ("begin tran", is_batch "begin tran"); F.Reply (P.Reply, F.envchange_begin_tx 8L ^ F.done_ ());
          F.Expect ("rollback in tx 8", fun m -> is_batch "if @@trancount > 0 rollback" m && descriptor m = 8L);
          F.Reply (P.Reply, envchange_rollback 8L ^ F.done_ ());
          F.Expect ("begin tran", is_batch "begin tran"); F.Reply (P.Reply, F.envchange_begin_tx 9L ^ F.done_ ());
          F.Expect ("rpc in tx 9", fun m -> is P.Rpc m && descriptor m = 9L);
          F.Reply
            ( P.Reply,
              F.error ~cls:13 ~number:1205 ~text:"Transaction (Process ID 52) was deadlocked on lock resources with another process and has been chosen as the deadlock victim. Rerun the transaction." ()
              ^ envchange_rollback 9L ^ F.done_ ~status:F.done_error () );
          F.Expect ("rollback, already rolled back", is_batch "if @@trancount > 0 rollback"); F.Reply (P.Reply, F.done_ ()); F.Wait_eof ])
      (fun c ->
        Run.eq ~show:(show_out show_int (show_tx Fun.id)) (M.transaction c (fun _ -> Error "no")) (O.Refused (M.Rolled_back "no"));
        let seen = ref [] in
        let r =
          M.transaction c (fun t ->
              (match M.exec_count t write_q one with
               | O.Refused (M.Failed (M.Query ("1205", m))) -> seen := m :: !seen
               | o -> seen := show_out show_int show_we_c o :: !seen);
              (match M.exec_count t write_q one with
               | O.Refused (M.Failed (M.Connection m)) -> seen := m :: !seen
               | o -> seen := show_out show_int show_we_c o :: !seen);
              Ok 1)
        in
        Run.eq ~show:(show_out show_int (show_tx Fun.id)) r (O.Refused (M.Tx_failed (M.Connection "transaction aborted")));
        (match List.rev !seen with
         | [ deadlock; aborted ] ->
             Run.contains deadlock "deadlock victim";
             if String.length deadlock > 160 || String.ends_with ~suffix:"." deadlock then failwith ("not clipped: " ^ deadlock);
             Run.eq ~show:Fun.id aborted "transaction aborted"
         | l -> failwith (String.concat " | " l))));
  (* the reply is classified before commit; a refused reply is rolled back, never committed *)
  Run.register "mssql-rt: implicit batch transaction: two result sets roll back, Refused" (fun () ->
    let two =
      F.colmetadata [ F.Int_col "id" ] ^ F.row [ F.int_val (Some 1) ] ^ F.done_ ~status:F.done_more ~count:1L ()
      ^ F.colmetadata [ F.Int_col "b" ] ^ F.row [ F.int_val (Some 2) ] ^ F.done_ ~count:1L ()
    in
    with_conn
      (clear_login
      @ [ F.Expect ("begin tran", is_batch "begin tran"); F.Reply (P.Reply, F.envchange_begin_tx 11L ^ F.done_ ());
          F.Expect ("rpc in tx 11", fun m -> is P.Rpc m && descriptor m = 11L); F.Reply (P.Reply, two);
          F.Expect ("rollback, not commit", fun m -> is_batch "if @@trancount > 0 rollback" m && descriptor m = 11L);
          F.Reply (P.Reply, envchange_rollback 11L ^ F.done_ ()); F.Wait_eof ])
      (fun c -> Run.eq ~show:(show_out (fun _ -> "rows") show_we_c) (M.exec c batch_q one) (O.Refused (M.Failed (M.Query ("result-sets", "2"))))));
  Run.register "mssql-rt: implicit batch transaction: an output row that does not decode rolls back, Refused" (fun () ->
    let bq = S.mssql_batch_query "declare @n int; select id, name from t where id > @id and name <> @name" enc ptypes (fun row -> column row "nope" S.to_int_opt) conflicts in
    with_conn
      (clear_login
      @ [ F.Expect ("begin tran", is_batch "begin tran"); F.Reply (P.Reply, F.envchange_begin_tx 12L ^ F.done_ ());
          F.Expect ("rpc in tx 12", fun m -> is P.Rpc m && descriptor m = 12L); F.Reply (P.Reply, rows3);
          F.Expect ("rollback, not commit", is_batch "if @@trancount > 0 rollback"); F.Reply (P.Reply, envchange_rollback 12L ^ F.done_ ());
          F.Wait_eof ])
      (fun c -> Run.eq ~show:(show_out (fun _ -> "rows") show_we_c) (M.exec c bq one) (O.Refused (M.Failed (M.Decode (S.Missing_column "nope"))))));
  Run.register "mssql-rt: implicit batch transaction: a refused commit is Unknown" (fun () ->
    with_conn
      (clear_login
      @ [ F.Expect ("begin tran", is_batch "begin tran"); F.Reply (P.Reply, F.envchange_begin_tx 13L ^ F.done_ ());
          F.Expect ("rpc in tx 13", is P.Rpc); F.Reply (P.Reply, F.done_ ~count:1L ());
          F.Expect ("commit", is_batch "commit"); F.Reply (P.Reply, error_reply 3902 "The COMMIT TRANSACTION request has no corresponding BEGIN TRANSACTION.");
          F.Expect ("rollback after the refused commit", is_batch "if @@trancount > 0 rollback"); F.Reply (P.Reply, F.done_ ()); F.Wait_eof ])
      (fun c ->
        Run.eq ~show:(show_out show_int show_we_c) (M.exec_count c batch_q one)
          (O.Unknown (M.Failed (M.Query ("3902", "The COMMIT TRANSACTION request has no corresponding BEGIN TRANSACTION"))))));
  (* no row count under exec-count inside the implicit transaction rolls back, never commits *)
  Run.register "mssql-rt: implicit batch transaction: exec-count with no DONE_COUNT rolls back, Refused" (fun () ->
    with_conn
      (clear_login
      @ [ F.Expect ("begin tran", is_batch "begin tran"); F.Reply (P.Reply, F.envchange_begin_tx 14L ^ F.done_ ());
          F.Expect ("rpc in tx 14", fun m -> is P.Rpc m && descriptor m = 14L); F.Reply (P.Reply, F.done_ ());
          F.Expect ("rollback, not commit", fun m -> is_batch "if @@trancount > 0 rollback" m && descriptor m = 14L);
          F.Reply (P.Reply, envchange_rollback 14L ^ F.done_ ()); F.Wait_eof ])
      (fun c ->
        Run.eq ~show:(show_out show_int show_we_c) (M.exec_count c batch_q one)
          (O.Refused (M.Failed (M.Query ("count", "no DONE_COUNT"))))));
  Run.register "mssql-rt: implicit batch transaction: exec-count with no DONE_COUNT and a failed rollback is Unknown" (fun () ->
    with_conn
      (clear_login
      @ [ F.Expect ("begin tran", is_batch "begin tran"); F.Reply (P.Reply, F.envchange_begin_tx 15L ^ F.done_ ());
          F.Expect ("rpc in tx 15", is P.Rpc); F.Reply (P.Reply, F.done_ ());
          F.Expect ("rollback", is_batch "if @@trancount > 0 rollback"); F.Reply (P.Reply, error_reply ~cls:20 4014 "A fatal error occurred.");
          F.Wait_eof ])
      (fun c ->
        Run.eq ~show:(show_out show_int show_we_c) (M.exec_count c batch_q one)
          (O.Unknown (M.Failed (M.Query ("count", "no DONE_COUNT"))));
        Run.eq (M.broken c) true));
  (* describe_rows refuses a second result set as fetch does *)
  Run.register "mssql-rt: describe_rows refuses two result sets" (fun () ->
    let two =
      F.colmetadata [ F.Int_col "id" ] ^ F.row [ F.int_val (Some 1) ] ^ F.done_ ~status:F.done_more ~count:1L ()
      ^ F.colmetadata [ F.Int_col "a"; F.Int_col "b" ] ^ F.row [ F.int_val (Some 2); F.int_val (Some 3) ] ^ F.done_ ~count:1L ()
    in
    with_conn
      (clear_login @ [ F.Expect ("batch", is_batch "select 1; select 2, 3"); F.Reply (P.Reply, two) ])
      (fun c -> Run.eq ~show:(show_res (fun _ -> "rows")) (M.describe_rows c "select 1; select 2, 3") (Error (M.Query ("result-sets", "2")))));
  (* exec_batch sends the text as one SQLBatch (no driver begin tran) and answers the reply's count *)
  let show_count = function None -> "None" | Some n -> "Some " ^ string_of_int n in
  let ddl = "create table t (id int primary key)" and upd = "update t set v = 1" in
  Run.register "mssql-rt: exec_batch over the fake: DDL None, count 3, error 2714" (fun () ->
    with_conn
      (clear_login
      @ [ F.Expect ("ddl batch", is_batch ddl); F.Reply (P.Reply, F.done_ ());
          F.Expect ("update batch", is_batch upd);
          F.Reply (P.Reply, F.done_ ~token:'\xFF' ~status:F.done_more ~count:3L () ^ F.done_ ());
          F.Expect ("ddl batch again", is_batch ddl);
          F.Reply (P.Reply, error_reply 2714 "There is already an object named 't' in the database.") ])
      (fun c ->
        Run.eq ~show:(show_res show_count) (M.exec_batch c ddl) (Ok None);
        Run.eq ~show:(show_res show_count) (M.exec_batch c upd) (Ok (Some 3));
        Run.eq ~show:(show_res show_count) (M.exec_batch c ddl)
          (Error (M.Query ("2714", "There is already an object named 't' in the database")));
        Run.eq (M.broken c) false));

  Run.register "mssql-rt: exec maps 515 to Not_null and 547 FOREIGN KEY to Foreign_key (English templates)" (fun () ->
    with_conn
      (clear_login
      @ [ F.Expect ("rpc", is P.Rpc);
          F.Reply (P.Reply, error_reply 515 "Cannot insert the value NULL into column 'name', table 'nl.dbo.t'; column does not allow nulls. INSERT fails.");
          F.Expect ("rpc", is P.Rpc);
          F.Reply
            ( P.Reply,
              error_reply 547 "The INSERT statement conflicted with the FOREIGN KEY constraint \"FK_t_u\". The conflict occurred in database \"nl\", table \"dbo.u\", column 'id'." ) ])
      (fun c ->
        Run.eq ~show:(show_out (fun _ -> "rows") show_we_c) (M.exec c write_q one) (O.Refused (M.Not_null "name"));
        Run.eq ~show:(show_out (fun _ -> "rows") show_we_c) (M.exec c write_q one) (O.Refused (M.Foreign_key "FK_t_u"))));
  Run.register "mssql-rt: fetch on a class-20 error is Connection and breaks the session" (fun () ->
    with_conn
      (clear_login @ [ F.Expect ("rpc", is P.Rpc); F.Reply (P.Reply, error_reply ~cls:20 4014 "A fatal error occurred."); F.Wait_eof ])
      (fun c ->
        Run.eq ~show:(show_res show_rows) (M.fetch c read_q one) (Error (M.Connection "4014: A fatal error occurred"));
        Run.eq (M.broken c) true));
  Run.register "mssql-rt: a transaction callback that raises rolls back and re-raises" (fun () ->
    with_conn
      (clear_login
      @ [ F.Expect ("begin tran", is_batch "begin tran"); F.Reply (P.Reply, F.envchange_begin_tx 14L ^ F.done_ ());
          F.Expect ("rollback in tx 14", fun m -> is_batch "if @@trancount > 0 rollback" m && descriptor m = 14L);
          F.Reply (P.Reply, envchange_rollback 14L ^ F.done_ ()); F.Wait_eof ])
      (fun c ->
        match M.transaction c (fun _ -> failwith "boom") with
        | exception Failure m -> Run.eq ~show:Fun.id m "boom"
        | o -> failwith (show_out (fun () -> "()") (show_tx Fun.id) o)));
  Run.register "mssql-rt: a class-20 error is Connection and breaks the session" (fun () ->
    with_conn
      (clear_login @ [ F.Expect ("rpc", is P.Rpc); F.Reply (P.Reply, error_reply ~cls:20 4014 "A fatal error occurred while reading the input stream from the network."); F.Wait_eof ])
      (fun c ->
        (match M.exec c write_q one with
         | O.Unknown (M.Failed (M.Connection m)) -> Run.contains m "4014: A fatal error"
         | o -> failwith (show_out (fun _ -> "rows") show_we_c o));
        Run.eq (M.broken c) true;
        Run.eq ~show:(show_res show_rows) (M.fetch c read_q one) (Error (M.Connection "broken"))));
  Run.register "mssql-rt: pool reuses one connection; the return resets it and the SET batch carries RESETCONNECTION" (fun () ->
    F.run
      (clear_login
      @ [ F.Expect ("rpc, no reset", fun m -> is P.Rpc m && not (reset_bit m)); F.Reply (P.Reply, rows3);
          F.Expect ("set batch with RESETCONNECTION", fun m -> is_batch M.set_batch m && reset_bit m);
          F.Reply (P.Reply, F.envchange_reset_ack ^ F.done_ ());
          F.Expect ("rpc after setup, no reset", fun m -> is P.Rpc m && not (reset_bit m)); F.Reply (P.Reply, F.done_ ~count:1L ()) ])
      (fun fd ->
        Eio_main.run (fun env ->
            Eio.Switch.run (fun sw ->
                let net, clock = env_of env in
                let opened = ref 0 in
                let tr () = incr opened; Nl_rt_tds.Tds_conn.Fd fd in
                let p = ok (M.pool_via ~read_only:false sw net clock tr (cfg ()) 1) in
                Run.eq !opened 1;
                let r1 = M.with_conn p (fun c -> M.fetch c read_q one) in
                Run.eq (Result.is_ok r1) true;
                let r2 = M.with_conn p (fun c -> match M.exec_count c write_q one with O.Done n -> Ok n | _ -> Error "count") in
                Run.eq (r2 = Ok 1) true;
                Run.eq !opened 1;
                M.close_pool p;
                Run.eq (match M.with_conn p (fun _ -> Ok ()) with Error (M.Pool_error (M.Connection "pool closed")) -> true | _ -> false) true))));
  Run.register "mssql-rt: pool drops a broken connection and opens a new one" (fun () ->
    F.run
      (clear_login @ [ F.Expect ("rpc", is P.Rpc); F.Reply (P.Reply, error_reply ~cls:20 4014 "fatal"); F.Wait_eof ])
      (fun fd1 ->
        F.run
          (clear_login @ [ F.Expect ("rpc on the new connection, no reset", fun m -> is P.Rpc m && not (reset_bit m)); F.Reply (P.Reply, F.done_ ~count:1L ()) ])
          (fun fd2 ->
            Eio_main.run (fun env ->
                Eio.Switch.run (fun sw ->
                    let net, clock = env_of env in
                    let fds = ref [ fd1; fd2 ] in
                    let tr () = match !fds with fd :: rest -> fds := rest; Nl_rt_tds.Tds_conn.Fd fd | [] -> failwith "no more transports" in
                    let p = ok (M.pool_via ~read_only:false sw net clock tr (cfg ()) 1) in
                    let count () = M.with_conn p (fun c -> match M.exec_count c write_q one with O.Done n -> Ok n | o -> Error (show_out show_int show_we_c o)) in
                    (match count () with Error (M.Returned m) -> Run.contains m "Connection" | _ -> failwith "first");
                    Run.eq (count () = Ok 1) true;
                    Run.eq !fds [])))))

let commit_pool_tls () =
  Run.register "mssql-rt: transaction whose COMMIT is not answered is Unknown (Tx-failed)" (fun () ->
    with_conn
      (clear_login
      @ [ F.Expect ("begin tran", is_batch "begin tran"); F.Reply (P.Reply, F.envchange_begin_tx 9L ^ F.done_ ());
          F.Expect ("commit", is_batch "commit"); F.Close ])
      (fun c ->
        match M.transaction c (fun _ -> Ok 1) with
        | O.Unknown (M.Tx_failed (M.Connection _)) -> ()
        | o -> failwith (show_out show_int (show_tx Fun.id) o)));
  Run.register "mssql-rt: pool takes a lent connection back unless the callback closed it" (fun () ->
    F.run (clear_login @ [ F.Wait_eof ])
      (fun fd1 ->
        F.run
          (clear_login @ [ F.Expect ("rpc on the new connection", is P.Rpc); F.Reply (P.Reply, F.done_ ~count:1L ()) ])
          (fun fd2 ->
            Eio_main.run (fun env ->
                Eio.Switch.run (fun sw ->
                    let net, clock = env_of env in
                    let fds = ref [ fd1; fd2 ] in
                    let tr () = match !fds with fd :: rest -> fds := rest; Nl_rt_tds.Tds_conn.Fd fd | [] -> failwith "no more transports" in
                    let p = ok (M.pool_via ~read_only:false sw net clock tr (cfg ()) 1) in
                    Run.eq (List.length !fds) 1;
                    Run.eq (M.with_conn p (fun c -> M.close c; Ok ()) = Ok ()) true;
                    let count () = M.with_conn p (fun c -> match M.exec_count c write_q one with O.Done n -> Ok n | o -> Error (show_out show_int show_we_c o)) in
                    Run.eq (count () = Ok 1) true;
                    Run.eq !fds [])))));
  Run.register "mssql-rt: tls Off ignores the trust: Trust_any and Ca_bundle give the same clear login" (fun () ->
    List.iter
      (fun trust ->
        let cfg = M.make_config ~host:"fake" ~port:1433 ~user:"u" ~password:"p" ~database:"nl" ~tls:M.Off ~trust in
        with_conn ~cfg
          (clear_login @ [ F.Expect ("rpc", is P.Rpc); F.Reply (P.Reply, rows3) ])
          (fun c -> Run.eq (Result.is_ok (M.fetch c read_q one)) true))
      [ M.Trust_any; M.Ca_bundle ])

(* ---------- the error templates, without a server ---------- *)

let msg number text : Nl_rt_tds.Tds_tokens.msg = { number = Int32.of_int number; state = 1; cls = 16; text; server = "s"; proc = ""; line = 1l }

let templates () =
  Run.register "mssql-rt: error templates" (fun () ->
    let we n t = M.write_error_of_msg conflicts (msg n t) in
    let show = show_we_c in
    Run.eq ~show (we 2627 "Violation of UNIQUE KEY constraint 'UQ_t_name'. Cannot insert duplicate key in object 'dbo.t'.") (M.Conflict Dup_name);
    Run.eq ~show (we 2601 "Cannot insert duplicate key row in object 'dbo.t' with unique index 'UQ_t_name'. The duplicate key value is (x).") (M.Conflict Dup_name);
    Run.eq ~show (we 2601 "Cannot insert duplicate key row in object 'dbo.t' with unique index 'IX_other'.")
      (M.Failed (M.Query ("2601", "Cannot insert duplicate key row in object 'dbo.t' with unique index 'IX_other'")));
    Run.eq ~show (we 547 "The INSERT statement conflicted with the FOREIGN KEY constraint \"FK_t_u\". The conflict occurred in database \"nl\".") (M.Foreign_key "FK_t_u");
    Run.eq ~show (we 547 "The DELETE statement conflicted with the REFERENCE constraint \"FK_c_t\". The conflict occurred in database \"nl\".") (M.Foreign_key "FK_c_t");
    Run.eq ~show (we 547 "The UPDATE statement conflicted with the CHECK constraint \"CK_t\".") (M.Check "CK_t");
    (* a self-referencing key *)
    Run.eq ~show
      (we 547 "The INSERT statement conflicted with the FOREIGN KEY SAME TABLE constraint \"FK_t_parent\". The conflict occurred in database \"nl\", table \"dbo.t\", column 'id'.")
      (M.Foreign_key "FK_t_parent");
    Run.eq ~show
      (we 547 "The DELETE statement conflicted with the SAME TABLE REFERENCE constraint \"FK_t_parent\". The conflict occurred in database \"nl\".")
      (M.Foreign_key "FK_t_parent");
    Run.eq ~show (we 515 "Cannot insert the value NULL into column 'name', table 'nl.dbo.t'; column does not allow nulls. INSERT fails.") (M.Not_null "name");
    Run.eq ~show (we 1205 "deadlocked.") (M.Failed (M.Query ("1205", "deadlocked")));
    Run.eq ~show (we 2627 "no name here") (M.Failed (M.Query ("2627", "no name here")));
    let long = M.error_of_msg (msg 50000 (String.concat "" (List.init 100 (fun _ -> "\xC3\xBC")) ^ ".")) in
    match long with
    | M.Query ("50000", m) ->
        if String.length m > 160 then failwith "over 160 bytes";
        if not (String.is_valid_utf_8 m) then failwith "cut inside a character"
    | e -> failwith (show_err e))

(* ---------- Nl_rt_mssql_values ---------- *)

let show_v = function
  | Ty.Null -> "Null"
  | Ty.Bool b -> Printf.sprintf "Bool %b" b
  | Ty.Int n -> Printf.sprintf "Int %Ld" n
  | Ty.Float f -> Printf.sprintf "Float %h" f
  | Ty.Decimal { negative; digits; scale } -> Printf.sprintf "Decimal {%b; %S; %d}" negative digits scale
  | Ty.Text s -> Printf.sprintf "Text %S" s
  | Ty.Bytes s -> Printf.sprintf "Bytes %S" s
  | Ty.Date d -> Printf.sprintf "Date %d" d
  | Ty.Datetime2 { days; ticks; scale } -> Printf.sprintf "Datetime2 {%d; %Ld; %d}" days ticks scale
  | Ty.Datetimeoffset { days; ticks; scale; offset_min } -> Printf.sprintf "Datetimeoffset {%d; %Ld; %d; %d}" days ticks scale offset_min
  | Ty.Guid g -> Printf.sprintf "Guid %S" g

let show_enc = function Ok v -> "Ok " ^ show_v v | Error m -> "Error " ^ m
let enc_ t s = V.encode t (Some s)

(* encode, write as a parameter, then read back through Tds_values (the decoder replies use): the text round-trips *)
let round t s =
  match V.encode t (Some s) with
  | Error m -> "Error " ^ m
  | Ok v -> (
      let tt = Result.get_ok (V.tds_type t) in
      let b = Buffer.create 32 in
      Ty.write_type_info tt b;
      let info = Ty.read_type_info (B.cursor (Buffer.contents b)) in
      let vb = Buffer.create 32 in
      Ty.write_value tt v vb;
      let raw = Buffer.contents vb in
      (* the BYTELEN types: a length byte, then the value *)
      match Nl_rt_tds.Tds_values.decode info (Some (String.sub raw 1 (String.length raw - 1))) with
      | Ok (Some x) -> x
      | Ok None -> "NULL"
      | Error m -> "decode: " ^ m)

let days_2023_12_31 () = match V.encode S.Date (Some "2023-12-31") with Ok (Ty.Date d) -> d | _ -> failwith "date"

let values () =
  Run.register "mssql-values: ints by width; '' and out-of-range texts refused" (fun () ->
    Run.eq ~show:show_enc (enc_ (S.Int S.I8) "42") (Ok (Ty.Int 42L));
    Run.eq ~show:show_enc (enc_ (S.Int S.I8) "-9223372036854775808") (Ok (Ty.Int Int64.min_int));
    Run.eq ~show:show_enc (enc_ (S.Int S.I8) "") (Error "not an integer");
    Run.eq ~show:show_enc (enc_ (S.Int S.I8) "9223372036854775808") (Error "out of the 64-bit range");
    Run.eq ~show:show_enc (enc_ (S.Int S.I8) "0x10") (Error "not an integer");
    Run.eq ~show:show_enc (enc_ (S.Int S.I8) "+1") (Error "not an integer");
    Run.eq ~show:show_enc (enc_ (S.Int S.I1) "255") (Ok (Ty.Int 255L));
    Run.eq ~show:show_enc (enc_ (S.Int S.I1) "-1") (Error "-1 out of the tinyint range");
    Run.eq ~show:show_enc (enc_ (S.Int S.I2) "32768") (Error "32768 out of the smallint range");
    Run.eq ~show:show_enc (enc_ (S.Int S.I4) "-2147483649") (Error "-2147483649 out of the int range"));
  Run.register "mssql-values: floats, bits" (fun () ->
    Run.eq ~show:show_enc (enc_ (S.Float S.F8) "0.1") (Ok (Ty.Float 0.1));
    Run.eq ~show:show_enc (enc_ (S.Float S.F8) "-1.5e10") (Ok (Ty.Float (-1.5e10)));
    Run.eq ~show:show_enc (enc_ (S.Float S.F8) "NaN") (Error "not a finite float");
    Run.eq ~show:show_enc (enc_ (S.Float S.F8) "Infinity") (Error "not a finite float");
    Run.eq ~show:show_enc (enc_ (S.Float S.F4) "1e39") (Error "out of the float range");
    Run.eq ~show:show_enc (enc_ (S.Float S.F8) "") (Error "not a finite float");
    List.iter (fun (s, b) -> Run.eq ~show:show_enc (enc_ S.Bit s) (Ok (Ty.Bool b))) [ ("t", true); ("true", true); ("1", true); ("f", false); ("false", false); ("0", false) ];
    Run.eq ~show:show_enc (enc_ S.Bit "yes") (Error "not a bit (t, f, true, false, 0, 1)"));
  Run.register "mssql-values: decimals against (p, s)" (fun () ->
    let d = S.Decimal (19, 2) in
    Run.eq ~show:show_enc (enc_ d "12.34") (Ok (Ty.Decimal { negative = false; digits = "1234"; scale = 2 }));
    Run.eq ~show:show_enc (enc_ d "-0.50") (Ok (Ty.Decimal { negative = true; digits = "50"; scale = 2 }));
    Run.eq ~show:show_enc (enc_ d "-0.00") (Ok (Ty.Decimal { negative = false; digits = "0"; scale = 2 }));
    Run.eq ~show:show_enc (enc_ d "7") (Ok (Ty.Decimal { negative = false; digits = "7"; scale = 0 }));
    Run.eq ~show:show_enc (enc_ d "1.230") (Ok (Ty.Decimal { negative = false; digits = "123"; scale = 2 }));
    Run.eq ~show:show_enc (enc_ d "1.234") (Error "more than 2 fraction digits");
    Run.eq ~show:show_enc (enc_ (S.Decimal (4, 2)) "123.4") (Error "3 integer digits exceed decimal(4,2)");
    Run.eq ~show:show_enc (enc_ (S.Decimal (4, 2)) "0012.40") (Ok (Ty.Decimal { negative = false; digits = "1240"; scale = 2 }));
    List.iter (fun s -> Run.eq ~show:show_enc (enc_ d s) (Error "not a decimal")) [ ""; "1."; ".5"; "1e3"; "abc"; "--1"; "1.2.3" ];
    Run.eq ~show:Fun.id (round (S.Decimal (19, 4)) "-12.34") "-12.3400");
  Run.register "mssql-values: text, code page, sizes" (fun () ->
    Run.eq ~show:show_enc (enc_ (S.Nvarchar None) "\xC3\xBC\xE2\x82\xAC") (Ok (Ty.Text "\xC3\xBC\xE2\x82\xAC"));
    Run.eq ~show:show_enc (enc_ (S.Varchar None) "\xE2\x82\xAC") (Ok (Ty.Text "\xE2\x82\xAC"));
    (match enc_ (S.Varchar None) "\xC4\x81" with Error m -> Run.contains m "CP1252" | r -> failwith (show_enc r));
    (match enc_ (S.Nvarchar (Some 2)) "abc" with Error m -> Run.contains m "nvarchar(2)" | r -> failwith (show_enc r));
    Run.eq ~show:show_enc (enc_ (S.Nvarchar None) "\xFF") (Error "malformed UTF-8"));
  Run.register "mssql-values: guid, date, datetime2, datetimeoffset round-trip through Tds_values" (fun () ->
    let g = "6F9619FF-8B86-D011-B42D-00C04FC964FF" in
    Run.eq ~show:show_enc (enc_ S.Guid g) (Ok (Ty.Guid "\xFF\x19\x96\x6F\x86\x8B\x11\xD0\xB4\x2D\x00\xC0\x4F\xC9\x64\xFF"));
    Run.eq ~show:Fun.id (round S.Guid (String.lowercase_ascii g)) g;
    Run.eq ~show:show_enc (enc_ S.Guid "6F9619FF8B86D011B42D00C04FC964FF") (Error "not a guid XXXXXXXX-XXXX-XXXX-XXXX-XXXXXXXXXXXX");
    Run.eq ~show:show_enc (enc_ S.Date "0001-01-01") (Ok (Ty.Date 0));
    List.iter (fun d -> Run.eq ~show:Fun.id (round S.Date d) d) [ "2024-02-29"; "1970-01-01"; "9999-12-31" ];
    Run.eq ~show:show_enc (enc_ S.Date "2023-02-29") (Error "not a date YYYY-MM-DD in 0001..9999");
    Run.eq ~show:show_enc (enc_ S.Date "0000-01-01") (Error "not a date YYYY-MM-DD in 0001..9999");
    Run.eq ~show:Fun.id (round (S.Datetime2 6) "2024-05-06 07:08:09.123456") "2024-05-06 07:08:09.123456";
    Run.eq ~show:Fun.id (round (S.Datetime2 6) "2024-05-06T07:08:09.5") "2024-05-06 07:08:09.500000";
    Run.eq ~show:Fun.id (round (S.Datetime2 0) "2024-05-06 07:08:09.000000") "2024-05-06 07:08:09";
    Run.eq ~show:show_enc (enc_ (S.Datetime2 0) "2024-05-06 07:08:09.5") (Error "more than 0 fraction digits");
    Run.eq ~show:show_enc (enc_ (S.Datetime2 6) "2024-05-06 07:08:09+00:00") (Error "a datetime2 has no offset");
    Run.eq ~show:Fun.id (round (S.Datetimeoffset 6) "2024-05-06 07:08:09.123456+02:00") "2024-05-06 07:08:09.123456+02:00";
    (* Instant.t-to-sql prints T and Z *)
    Run.eq ~show:Fun.id (round (S.Datetimeoffset 6) "2024-05-06T07:08:09.5Z") "2024-05-06 07:08:09.500000+00:00";
    Run.eq ~show:Fun.id (round (S.Datetimeoffset 6) "2024-01-01 00:30:00-05:30") "2024-01-01 00:30:00.000000-05:30";
    Run.eq ~show:show_enc (enc_ (S.Datetimeoffset 6) "2024-01-01 00:30:00+01:00")
      (Ok (Ty.Datetimeoffset { days = days_2023_12_31 (); ticks = 84600L; scale = 0; offset_min = 60 }));
    Run.eq ~show:show_enc (enc_ (S.Datetimeoffset 6) "2024-01-01 00:30:00") (Error "no offset (Z or +HH:MM)");
    Run.eq ~show:show_enc (enc_ (S.Datetimeoffset 6) "2024-01-01 00:30:00+15:00") (Error "offset not +HH:MM within 14:00"));
  Run.register "mssql-values: varbinary, NULL, unsupported, message length" (fun () ->
    Run.eq ~show:show_enc (enc_ (S.Varbinary None) "0xDEad") (Ok (Ty.Bytes "\xDE\xAD"));
    Run.eq ~show:show_enc (enc_ (S.Varbinary None) "\\x00ff") (Ok (Ty.Bytes "\x00\xFF"));
    Run.eq ~show:show_enc (enc_ (S.Varbinary None) "abc") (Error "not hex");
    Run.eq ~show:show_enc (V.encode (S.Int S.I8) None) (Ok Ty.Null);
    Run.eq ~show:show_enc (V.encode (S.Nvarchar (Some 4)) None) (Ok Ty.Null);
    Run.eq ~show:show_enc (enc_ (S.Unsupported "geo") "1") (Error "unsupported type geo");
    (match V.encode (S.Unsupported (String.make 300 'n')) (Some "z") with
     | Error m -> if String.length m > 160 then failwith "over 160 bytes"
     | Ok _ -> failwith "accepted");
    Run.eq ~show:Fun.id (V.message "Login failed.  ") "Login failed");
  Run.register "mssql-values: a reply row by column name" (fun () ->
    let row = V.row [ "id"; "name"; "id" ] [ Some "1"; None; Some "2" ] in
    Run.eq (S.columns row) [ "id"; "name"; "id" ];
    Run.eq (S.column_opt row "id") (Some (Some "1"));
    Run.eq (S.column_opt row "name") (Some None);
    Run.eq (S.to_int_opt (Option.join (S.column_opt row "id"))) (Some 1))

(* the setup text, pinned literally (the fake compares against [M.set_batch]) *)
let set_text () =
  Run.register "mssql-rt: the SET batch text" (fun () ->
    Run.eq ~show:Fun.id M.set_batch
      "SET TRANSACTION ISOLATION LEVEL READ COMMITTED; SET XACT_ABORT ON; SET TEXTSIZE 2147483647; SET ANSI_NULLS ON; SET ANSI_PADDING ON; SET ANSI_WARNINGS ON; SET ARITHABORT ON; SET CONCAT_NULL_YIELDS_NULL ON; SET QUOTED_IDENTIFIER ON; SET NUMERIC_ROUNDABORT OFF")

let init () =
  set_text ();
  rt ();
  commit_pool_tls ();
  deploy ();
  templates ();
  values ()
