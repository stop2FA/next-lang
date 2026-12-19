(* Nl_rt_mssql against a real SQL Server. Everything here connects, so it runs only when
   NL_MSSQL_TEST_DB=host:port:user:database:PASSWORD_ENV is set by hand (the password is read from the variable it
   names; TLS Required with Trust_any, the self-signed common case); otherwise one passing "skipped" test is
   registered and nothing below runs. The queries are built at the OCaml level, so the #temp table the checker
   refuses in nl text is used here to keep the database untouched. *)
module S = Nl_rt.Sql
module M = Nl_rt_mssql

let fail fmt = Printf.ksprintf failwith fmt

let show_err = function
  | M.Connection m -> Printf.sprintf "Connection %S" m
  | M.Query (c, m) -> Printf.sprintf "Query (%S, %S)" c m
  | M.Decode _ -> "Decode _"

let show_out = function
  | Nl_rt.Outcome.Done _ -> "Done _"
  | Refused (M.Failed e) | Unknown (M.Failed e) -> "Failed (" ^ show_err e ^ ")"
  | Refused _ -> "Refused _"
  | Unknown _ -> "Unknown _"

let config_of spec =
  match String.split_on_char ':' spec with
  | [ host; port; user; database; penv ] ->
      let password = Nl_rt.Secret.of_string (Option.value (Sys.getenv_opt penv) ~default:"") in
      M.make_config ~host ~port:(int_of_string port) ~user ~password ~database ~tls:M.Required ~trust:M.Trust_any
  | _ -> fail "NL_MSSQL_TEST_DB is host:port:user:database:PASSWORD_ENV, got %S" spec

let ok what = function Ok x -> x | Error e -> fail "%s: %s" what (show_err e)

type dup = Dup_v

let live spec () =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let net = (Eio.Stdenv.net env :> Nl_rt_eio.net) and clock = (Eio.Stdenv.clock env :> Nl_rt_eio.clock) in
  let cfg = config_of spec in
  let unit_q t = S.mssql_write_query t S.no_params [] S.no_rows (function "UQ_nl_t_v" -> Some Dup_v | _ -> None) in
  (* read-only intent: SQL Server has no session guard, so only the connection opens; the ro kind is static *)
  let ro = ok "connect_read_only" (M.connect_read_only sw net clock cfg) in
  M.close ro;
  let c = ok "connect" (M.connect sw net clock cfg) in
  (match M.exec c (unit_q "create table #nl_t (id bigint primary key, v nvarchar(20) constraint UQ_nl_t_v unique, n int)") () with
   | Done _ -> ()
   | o -> fail "create: %s" (show_out o));
  let insert =
    S.mssql_write_query "insert into #nl_t (id, v) values (@id, @v)"
      (fun (id, v) -> [ ("id", S.of_int id); ("v", S.of_string v) ])
      [ ("id", S.Int S.I8); ("v", S.Nvarchar (Some 20)) ]
      S.no_rows
      (function "UQ_nl_t_v" -> Some Dup_v | _ -> None)
  in
  (match M.exec_count c insert (1, "a") with Done 1 -> () | o -> fail "insert: %s" (show_out o));
  (match M.exec c insert (2, "a") with Refused (M.Conflict Dup_v) -> () | o -> fail "conflict: %s" (show_out o));
  let select =
    S.mssql_read_query "select id, v, n from #nl_t where id >= @id order by id" (fun id -> [ ("id", S.of_int id) ]) [ ("id", S.Int S.I8) ] (fun row ->
        match (S.column_opt row "id", S.column_opt row "n") with
        | Some id, Some n -> ( match S.to_int_opt id with Some i -> Ok (i, n) | None -> Error (S.Bad_column ("id", "?")))
        | _ -> Error (S.Missing_column "id"))
  in
  (match M.fetch c select 0 with Ok [ (1, None) ] -> () | Ok _ -> fail "fetch rows" | Error e -> fail "fetch: %s" (show_err e));
  (match M.transaction c (fun t -> match M.exec t insert (3, "c") with Done _ -> Error "x" | o -> fail "tx insert: %s" (show_out o)) with
   | Refused (M.Rolled_back "x") -> ()
   | _ -> fail "rollback");
  (match M.fetch c select 0 with Ok [ _ ] -> () | _ -> fail "fetch after rollback");
  M.close c;
  let p = ok "pool" (M.pool sw net clock cfg 2) in
  let one = S.mssql_read_query "select 1 as x" S.no_params [] (fun row -> match S.column_opt row "x" with Some v -> Ok v | None -> Error (S.Missing_column "x")) in
  for _ = 1 to 4 do
    match M.with_conn p (fun c -> M.fetch c one ()) with
    | Ok [ Some "1" ] -> ()
    | Ok _ -> fail "pool fetch rows"
    | Error (M.Returned e) | Error (M.Pool_error e) -> fail "pool: %s" (show_err e)
  done;
  M.close_pool p

let init () =
  match Sys.getenv_opt "NL_MSSQL_TEST_DB" with
  | None -> Run.register "mssql-live: skipped (NL_MSSQL_TEST_DB unset)" (fun () -> ())
  | Some spec -> Run.register "mssql-live: connect, read-only intent, conflict, decode, rollback, pool" (live spec)
