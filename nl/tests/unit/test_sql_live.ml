(* Nl_rt_sql's error mapping is tested without a server ("sql-live: shapes"); everything that
   connects runs only when NL_SQL_TEST_DB=host:port:user:database:PASSWORD_ENV is set by hand, and
   registers one passing "skipped" test otherwise. *)
module S = Nl_rt.Sql
module Q = Nl_rt_sql

let show_err = function
  | Q.Connection m -> Printf.sprintf "Connection %S" m
  | Q.Query (c, m) -> Printf.sprintf "Query (%S, %S)" c m
  | Q.Decode (S.Missing_column c) -> Printf.sprintf "Decode (Missing_column %S)" c
  | Q.Decode (S.Null_column c) -> Printf.sprintf "Decode (Null_column %S)" c
  | Q.Decode (S.Bad_column (c, v)) -> Printf.sprintf "Decode (Bad_column (%S, %S))" c v

let show_we show_c = function
  | Q.Conflict c -> "Conflict " ^ show_c c
  | Q.Check n -> Printf.sprintf "Check %S" n
  | Q.Foreign_key n -> Printf.sprintf "Foreign_key %S" n
  | Q.Not_null n -> Printf.sprintf "Not_null %S" n
  | Q.Failed e -> "Failed (" ^ show_err e ^ ")"

let show_out show_a show_c = function
  | Nl_rt.Outcome.Done a -> "Done " ^ show_a a
  | Refused e -> "Refused (" ^ show_we show_c e ^ ")"
  | Unknown e -> "Unknown (" ^ show_we show_c e ^ ")"

let fail fmt = Printf.ksprintf failwith fmt

let response ?(custom = []) code message : Pgx.Error_response.t = { code; severity = "ERROR"; message; custom }

type order_conflict = Duplicate_invoice | Slot_taken

let order_conflicts = function "orders_invoice_key" -> Some Duplicate_invoice | "slot_excl" -> Some Slot_taken | _ -> None
let show_oc = function Duplicate_invoice -> "Duplicate_invoice" | Slot_taken -> "Slot_taken"

let shapes () =
  let we r = Q.write_error_of_response order_conflicts r in
  let show = show_we show_oc in
  Run.eq ~show (we (response ~custom:[ ('n', "orders_invoice_key") ] "23505" "duplicate key")) (Q.Conflict Duplicate_invoice);
  (match we (response ~custom:[ ('n', "orders_pkey") ] "23505" "duplicate key") with
   | Q.Failed (Q.Query ("23505", m)) -> Run.contains m "duplicate key"
   | e -> fail "unknown constraint: %s" (show e));
  (* an exclusion violation (23P01) is the 23505 arm *)
  Run.eq ~show (we (response ~custom:[ ('n', "slot_excl") ] "23P01" "conflicting key value violates exclusion constraint")) (Q.Conflict Slot_taken);
  (match we (response ~custom:[ ('n', "other_excl") ] "23P01" "exclusion") with
   | Q.Failed (Q.Query ("23P01", _)) -> ()
   | e -> fail "unknown exclusion constraint: %s" (show e));
  Run.eq ~show (we (response ~custom:[ ('n', "orders_qty_check"); ('t', "orders") ] "23514" "check")) (Q.Check "orders_qty_check");
  Run.eq ~show (we (response ~custom:[ ('n', "orders_customer_fkey") ] "23503" "fk")) (Q.Foreign_key "orders_customer_fkey");
  Run.eq ~show (we (response ~custom:[ ('c', "qty"); ('t', "orders") ] "23502" "null")) (Q.Not_null "qty");
  Run.eq ~show (we (response "42P01" "relation \"nope\" does not exist")) (Q.Failed (Q.Query ("42P01", "relation \"nope\" does not exist")));
  (match Q.error_of_response (response "25006" "cannot execute CREATE TABLE in a read-only transaction") with
   | Q.Query ("25006", _) -> ()
   | e -> fail "read-only: %s" (show_err e))

(* host:port:user:database:PASSWORD_ENV; the password is read from the variable it names *)
let config_of spec =
  match String.split_on_char ':' spec with
  | [ host; port; user; database; penv ] ->
      let password = Nl_rt.Secret.of_string (Option.value (Sys.getenv_opt penv) ~default:"") in
      Q.make_config ~host ~port:(int_of_string port) ~user ~password ~database
  | _ -> fail "NL_SQL_TEST_DB is host:port:user:database:PASSWORD_ENV, got %S" spec

let ok_or what show = function Ok x -> x | Error e -> fail "%s: %s" what (show e)

type item = { id : int; v : string; n : int option }

let show_items l =
  "[" ^ String.concat "; " (List.map (fun i -> Printf.sprintf "{%d %S %s}" i.id i.v (match i.n with None -> "None" | Some n -> string_of_int n)) l) ^ "]"

let col row c = match S.column_opt row c with None -> Error (S.Missing_column c) | Some v -> Ok v
let ( let* ) = Result.bind

let req row c conv =
  let* v = col row c in
  match v with None -> Error (S.Null_column c) | Some s -> ( match conv v with Some x -> Ok x | None -> Error (S.Bad_column (c, s)))

let item_rows row =
  let* id = req row "id" S.to_int_opt in
  let* v = req row "v" S.to_string_opt in
  let* n = col row "n" in
  Ok { id; v; n = S.to_int_opt n }

let item_rows_strict row =
  let* id = req row "id" S.to_int_opt in
  let* v = req row "v" S.to_string_opt in
  let* n = req row "n" S.to_int_opt in
  Ok { id; v; n = Some n }

type nl_t_conflict = Dup_v

let live spec () =
  Eio_main.run @@ fun env ->
  let net = (Eio.Stdenv.net env :> Nl_rt_eio.net) in
  let cfg = config_of spec in
  let unit_out = show_out (fun _ -> "rows") (fun _ -> "_") in
  (* read-only: the server refuses the write *)
  let ro = ok_or "connect_read_only" show_err (Q.connect_read_only net cfg) in
  let create = S.write_query "create temporary table nl_t (id int primary key, v text)" S.no_params S.no_rows S.any_conflict_of_sql in
  (match Q.exec ro create () with
   | Refused (Q.Failed (Q.Query ("25006", _))) -> ()
   | o -> fail "ro write: %s" (unit_out o));
  Q.close ro;
  let rw = ok_or "connect" show_err (Q.connect net cfg) in
  let create = S.write_query "create temporary table nl_t (id int primary key, v text, unique (v))" S.no_params S.no_rows S.any_conflict_of_sql in
  (match Q.exec rw create () with Done _ -> () | o -> fail "create: %s" (unit_out o));
  let insert =
    S.write_query "insert into nl_t (id, v) values (@id, @v)"
      (fun (id, v) -> [ ("id", S.of_int id); ("v", S.of_string v) ])
      S.no_rows
      (function "nl_t_v_key" -> Some Dup_v | _ -> None)
  in
  let show_ins = show_out (fun _ -> "rows") (fun Dup_v -> "Dup_v") in
  (match Q.exec rw insert (1, "a") with Done [] -> () | o -> fail "insert: %s" (show_ins o));
  (match Q.exec rw insert (2, "a") with Refused (Q.Conflict Dup_v) -> () | o -> fail "conflict: %s" (show_ins o));
  let select r = S.read_query "select id, v, null::int as n from nl_t order by id" S.no_params r in
  Run.eq ~show:show_items (ok_or "fetch" show_err (Q.fetch rw (select item_rows) ())) [ { id = 1; v = "a"; n = None } ];
  (match Q.fetch rw (select item_rows_strict) () with
   | Error (Q.Decode (S.Null_column "n")) -> ()
   | Error e -> fail "strict fetch: %s" (show_err e)
   | Ok l -> fail "strict fetch: Ok %s" (show_items l));
  (match Q.fetch_first rw (select item_rows) () with
   | Ok (Some { id = 1; _ }) -> ()
   | _ -> fail "fetch_first");
  (match
     Q.transaction rw (fun tx ->
         match Q.exec tx insert (3, "c") with Done _ -> Error "x" | o -> fail "tx insert: %s" (show_ins o))
   with
   | Refused (Q.Rolled_back "x") -> ()
   | Refused (Q.Rolled_back e) -> fail "rolled back %S" e
   | Refused (Q.Tx_failed e) | Unknown (Q.Tx_failed e) -> fail "tx failed: %s" (show_err e)
   | Unknown (Q.Rolled_back _) -> fail "unknown rollback"
   | Done () -> fail "tx committed");
  Run.eq ~show:show_items (ok_or "fetch after rollback" show_err (Q.fetch rw (select item_rows) ())) [ { id = 1; v = "a"; n = None } ];
  Q.close rw;
  let p = ok_or "pool" show_err (Q.pool net cfg 2) in
  let one = S.read_query "select 1 as x" S.no_params (fun row -> req row "x" S.to_int_opt) in
  let results = Array.make 4 0 in
  Eio.Fiber.all
    (List.init 4 (fun i () ->
         match Q.with_conn p (fun c -> Q.fetch c one ()) with
         | Ok [ x ] -> results.(i) <- x
         | Ok _ -> fail "pool fetch: row count"
         | Error (Q.Returned e) -> fail "pool fetch: %s" (show_err e)
         | Error (Q.Pool_error e) -> fail "pool: %s" (show_err e)));
  Run.eq (Array.to_list results) [ 1; 1; 1; 1 ];
  Q.close_pool p

let init () =
  Run.register "sql-live: shapes" shapes;
  match Sys.getenv_opt "NL_SQL_TEST_DB" with
  | None -> Run.register "sql-live: skipped (NL_SQL_TEST_DB unset)" (fun () -> ())
  | Some spec -> Run.register "sql-live: connect, ro refusal, conflict, decode, rollback, pool" (live spec)
