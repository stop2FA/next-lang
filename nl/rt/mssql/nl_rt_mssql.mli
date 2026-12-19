(** The IO half of the MSSQL dialect, the shims behind the running vals of
    [nl/prelude/mssql.nli]: connections, pools, [fetch], [exec], [exec_count] and [transaction] over [nl_rt.tds]
    (Tds_conn). Every call runs in the Eio fiber that makes it (no systhread): call it inside [Eio_main.run]. The
    connection's socket belongs to the switch given to {!connect} or {!pool}: it is closed when the switch finishes.
    Connecting passes host, port, user, password and database explicitly; nothing reads the environment.

    Session setup: right after LOGINACK the connection sends ONE SQLBatch, exactly {!set_batch}
    ([XACT_ABORT ON], so a runtime error aborts the statement and any open transaction), and sends it again as the
    first request after every pool return: the return calls [Tds_conn.reset], so that batch carries RESETCONNECTION
    and the next request runs on a clean, set-up session. A [batch-query]'s own [set] statements persist on the
    connection until that reset (the next pool return); nothing undoes them earlier. RESETCONNECTION does not reset
    the isolation level (MS-TDS 2.2.3.1), so {!set_batch} sets READ COMMITTED itself; [set implicit_transactions] is
    refused in a query text ([Nl_rt.Sql.tsql_refusal]).

    Errors: a server error is [Query (number, text)] (the decimal error number, the text clipped to 160
    bytes without a trailing period). LOGIN7 pins the language to us_english with INIT_LANG_FATAL (a server without
    it refuses the login), so the English message templates the constraint names are read from are reliable. A
    transport, TLS or framing failure, and a server error of class >= 20, close the session ([Connection _]; a pool
    drops it). [Connection "busy"] is a second request on a connection in use. *)

type conn
(** A session, or the handle a {!transaction} lends its callback (same session). An operation on a closed handle
    is [Connection "closed"] ([Connection "transaction ended"] for a transaction's handle after its callback), on a
    handle in use is [Connection "busy"], on a broken session [Connection "broken"], and inside a transaction a
    server error aborted is [Connection "transaction aborted"]. *)

type pool
(** [n] connections behind an [Eio.Semaphore] and an [Eio.Mutex]-guarded free list. *)

type tls = Nl_rt_tds.Tds_tls.mode = Off | Login_only | Required | Strict
(** [Off] clear text; [Login_only] TLS for LOGIN7 alone (a server answering ON or REQ encrypts the whole
    session; one answering NOT_SUP is refused:
    [Connection "tls: server refused encryption; use Off for a clear-text login"]); [Required] the whole session;
    [Strict] (TDS 8) is not supported: {!connect} answers [Connection "TDS 8 strict mode is not supported"]. *)

type trust = Nl_rt_tds.Tds_tls.trust = Ca_bundle | Fingerprint of string | Trust_any
(** The server certificate check (ignored under [Off]). *)

type config
(** Host, port, user, password, database, tls, trust, and the application name ["nl"]. *)

type error = Nl_rt.Sql.error = Connection of string | Query of string * string | Decode of Nl_rt.Sql.decode_error
(** [Query (number, message)]: the SQL Server error number in decimal; the runtime's own refusals use names:
    ["nl/param"], ["result-sets"], ["count"], ["nl/nested"]. A parameter the client refuses before sending is
    [Decode (Bad_column (name, why))], as a value the server could not take would be. *)

type 'c write_error = 'c Nl_rt.Sql.write_error =
  | Conflict of 'c
  | Check of string
  | Foreign_key of string
  | Not_null of string
  | Failed of error

type 'e tx_error = 'e Nl_rt.Sql.tx_error = Rolled_back of 'e | Tx_failed of error
type 'e pooled = 'e Nl_rt.Sql.pooled = Pool_error of error | Returned of 'e

val make_config :
  host:string -> port:int -> user:string -> password:string -> database:string -> tls:tls -> trust:trust -> config
(** Pure. [password] is the [Secret.t]; it is revealed only inside {!connect}. *)

val config_of_with :
  getenv:(string -> string option) ->
  under_test:bool ->
  tls:tls ->
  trust:trust ->
  Nl_rt.Deploy.settings ->
  (config, Nl_rt.Deploy.error) result
(** [Mssql.config-of] over a lookup and the test mark; [tls] and [trust] pass through to
    {!make_config} after [Nl_rt.Deploy.check]. Refusals, in order: [available = false] is [Unavailable env_name] (checked before any field is
    read: a [no-<env>] entry's fields are empty); [under_test] with [env_name <> "test"] is [Under_test env_name];
    [getenv password_env] unset or empty is [Password_unset password_env]. The password is never in an error, and
    nothing connects. *)

val config_of :
  Eio_unix.Stdenv.base -> tls:tls -> trust:trust -> Nl_rt.Deploy.settings -> (config, Nl_rt.Deploy.error) result
(** {!config_of_with} with [Sys.getenv_opt] and [Nl_rt.Deploy.marked] over [Nl_rt.under_test ()] (the in-process mark or
    an inherited [NL_TEST_CHILD=1]); the env is the capability token only. *)

val set_batch : string
(** The session setup batch, exactly:
    [SET TRANSACTION ISOLATION LEVEL READ COMMITTED; SET XACT_ABORT ON; SET TEXTSIZE 2147483647; SET ANSI_NULLS ON;
    SET ANSI_PADDING ON; SET ANSI_WARNINGS ON; SET ARITHABORT ON; SET CONCAT_NULL_YIELDS_NULL ON;
    SET QUOTED_IDENTIFIER ON; SET NUMERIC_ROUNDABORT OFF]. The isolation level is set because RESETCONNECTION does
    not reset it (MS-TDS 2.2.3.1). *)

val connect : Nl_rt_eio.sw -> Nl_rt_eio.net -> Nl_rt_eio.clock -> config -> (conn, error) result
(** TCP to the configured host and port under the switch; the clock bounds the login (15 s). Then {!set_batch}.
    Any failure is [Connection msg] (a refused login [Connection "18456: Login failed ..."]). *)

val connect_read_only : Nl_rt_eio.sw -> Nl_rt_eio.net -> Nl_rt_eio.clock -> config -> (conn, error) result
(** {!connect} with fReadOnlyIntent in LOGIN7 (an availability-group listener routes it to a readable secondary).
    SQL Server has no read-only session guard: the [ro] kind refuses [exec], [exec-count] and [transaction] at
    compile time, and that is the whole guard. *)

val close : conn -> unit
(** Closes the session; idempotent, never fails. On a transaction's handle it only ends the handle. *)

val fetch : conn -> ('p, 'r, unit) Nl_rt.Sql.query -> 'p -> ('r list, error) result
(** One [sp_executesql] RPC with typed parameters: the query's placeholder names ([@p1..] order) are matched by
    name to its [ptypes] (which are in the params record's FIELD order) and to the params function's values.
    [Nl_rt.Sql.declare_params] of the names-order list is the reference text of the [@params] declaration; the RPC
    encoder ([Tds_types.params_declaration] inside [Tds_conn]) must produce the same text, which a test pins. Before
    anything is sent: a name with no [ptypes] entry (or [ptypes = None]) is
    [Decode (Bad_column (name, "no parameter type"))], an [Unsupported] type
    [Decode (Bad_column (name, "unsupported type T"))], a text its type refuses (malformed, out of range, outside
    CP1252 for [Varchar]) [Decode (Bad_column (name, why))] ([Nl_rt_mssql_values.encode]); a name the params
    function did not give is [Query ("nl/param", _)], as under Postgres. Rows come back as [Tds_values] texts by
    column name; the first decode error is [Decode e]; a second result set is [Query ("result-sets", "n")], except for a
    [Mssql.read-flat-query] (kind [`Flat]), whose rows are every set's in arrival order, each built
    from its own set's columns. A server error is [Query (number, text)]. *)

val describe_rows : conn -> string -> (Nl_rt.Sql.row list, error) result
(** For [nl-sql describe] only: one SQLBatch of [text] (no parameters, nothing rewritten), its rows
    as (column name, decoded text) pairs in server column order. A server error is [Query (number, text)]; a second
    result set is [Query ("result-sets", "n")]. Not a prelude val: an nl program never runs untyped text. *)

val exec_batch : conn -> string -> (int option, error) result
(** OCaml only (no nl val): one SQLBatch of [text], run OUTSIDE any nl transaction wrapper: it
    opens none itself (no driver [begin tran]), so the migrate CLI wraps a file through {!transaction}. [Ok (Some n)]
    for the reply's count (the last count-bearing DONE / DONEINPROC), [Ok None] when none carries one (DDL); rows and
    result sets are ignored. A server error is [Query (number, text)]; a fatal failure is [Connection _] and breaks
    the connection. *)

val fetch_first : conn -> ('p, 'r, unit) Nl_rt.Sql.query -> 'p -> ('r option, error) result

val exec : conn -> ('p, 'r, 'c Nl_rt.Sql.write) Nl_rt.Sql.query -> 'p -> ('r list, 'c write_error) Nl_rt.Outcome.t
(** As {!fetch} for the request. [Done rows] (the [output] rows); [Refused e] for a refusal before sending
    ([Failed (Decode (Bad_column _))] or [Failed (Query ("nl/param", _))]), a refused handle, or a server error
    mapped by {!write_error_of_msg}; [Unknown (Failed (Connection m))] for a transport failure once the request may
    have been sent; [Unknown (Failed (Decode e))] for an output row that does not decode and
    [Unknown (Failed (Query ("result-sets", "n")))] for a second result set (the statement ran).
    A [batch-query] ([kind = `Batch]) outside a {!transaction} runs inside an implicit transaction the driver adds
    (SQLBatch [begin tran], the RPC, [commit]): a mid-batch error (XACT_ABORT) rolls the whole batch back
    ([if @@trancount > 0 rollback] is sent to be sure) and is [Refused]. The reply is classified before [commit]:
    a second result set, an output row that does not decode, or (under {!exec_count}) a reply with no row count is
    rolled back and is [Refused (Failed (Query ("result-sets", "n")))] / [Refused (Failed (Decode e))] /
    [Refused (Failed (Query ("count", "no DONE_COUNT")))] ([Unknown] of the same error when the rollback itself
    fails); only a clean reply is committed, and a refused or lost [commit] is [Unknown (Failed _)] (the mapped
    error). Inside a transaction any server error aborts the transaction. *)

val exec_count : conn -> ('p, 'r, 'c Nl_rt.Sql.write) Nl_rt.Sql.query -> 'p -> (int, 'c write_error) Nl_rt.Outcome.t
(** {!exec} answering the row count of the last count-bearing DONE or DONEINPROC of the reply (DONEPROC
    excluded): [Done n]; [Unknown (Failed (Query ("count", "no DONE_COUNT")))] when the reply carries
    none (a [batch-query] outside a transaction: rolled back first, [Refused] of that error); never a made-up count.
    [Sql_check]'s [sql/no-count] refuses at compile time a visible text [tsql_counted] rejects. *)

val transaction : conn -> (conn -> ('a, 'e) result) -> ('a, 'e tx_error) Nl_rt.Outcome.t
(** SQLBatch [begin tran] (its ENVCHANGE 8 descriptor goes into ALL_HEADERS of every later request, which
    [Tds_conn] does); the callback gets a fresh handle over the same session, dead after it.
    - [Done a]: the callback returned [Ok a] and [commit] succeeded (ENVCHANGE 9).
    - [Refused (Rolled_back e)]: the callback returned [Error e]; rolled back.
    - [Refused (Tx_failed err)]: [begin tran] failed, the rollback failed (the session is closed), the server
      refused [commit], the handle was refused, the call was nested ([Query ("nl/nested", _)], no savepoints), or
      the callback returned [Ok] after a server error had aborted the transaction (1205 or any error: XACT_ABORT
      ended it server-side): rolled back, [Connection "transaction aborted"].
    - [Unknown (Tx_failed (Connection m))]: the transport failed during [commit]; the commit is in doubt.
    A callback exception rolls back and is re-raised. *)

val pool : Nl_rt_eio.sw -> Nl_rt_eio.net -> Nl_rt_eio.clock -> config -> int -> (pool, error) result
(** [n] (>= 1) connections up front under the switch; a failure closes those already made and is the result. *)

val pool_read_only : Nl_rt_eio.sw -> Nl_rt_eio.net -> Nl_rt_eio.clock -> config -> int -> (pool, error) result

val with_conn : pool -> (conn -> ('a, 'e) result) -> ('a, 'e pooled) result
(** Waits for a slot and lends a fresh handle over a pooled session (dead after the callback). On return a live
    session gets [Tds_conn.reset] and re-sends {!set_batch} with its next request; a broken or closed one is dropped
    and the slot reconnects on its next acquisition (a failed reconnect is [Pool_error err]). The callback's
    [Error e] is [Error (Returned e)]; a callback exception closes the session and is re-raised. *)

val close_pool : pool -> unit
(** Closes every idle session; a lent one is closed when it comes back; [with_conn] afterwards is
    [Pool_error (Connection "pool closed")]. *)

(** {1 Exposed for tests} *)

val error_of_msg : Nl_rt_tds.Tds_tokens.msg -> error
(** [Query (string_of_int number, text)] (clipped to 160 bytes, no trailing period). *)

val write_error_of_msg : (string -> 'c option) -> Nl_rt_tds.Tds_tokens.msg -> 'c write_error
(** The English templates (us_english is pinned): 2627 [Violation of PRIMARY KEY|UNIQUE KEY constraint 'X'] and
    2601 [... with unique index 'X'] -> [Conflict c] when the query's conflict function knows [X], else
    [Failed (Query _)]; 547 with [CHECK] -> [Check X], with [FOREIGN KEY] (FOREIGN KEY SAME TABLE included) or
    [REFERENCE] -> [Foreign_key X] ([constraint "X"]); 515 [... into column 'X'] -> [Not_null X]; anything else
    (1205 included) and a template whose name cannot be read -> [Failed (Query (number, text))]. The name is the
    text between the opening quote and the next quote of the same kind, so a constraint or column name that itself
    contains a single or a double quote is cut there (and then usually matches no conflict: [Failed]). *)

val connect_via :
  read_only:bool ->
  Nl_rt_eio.sw ->
  Nl_rt_eio.net ->
  Nl_rt_eio.clock ->
  (unit -> Nl_rt_tds.Tds_conn.transport) ->
  config ->
  (conn, error) result
(** {!connect} over the transport the function returns (called once). [connect] passes
    [Net (host, port)]; the tests pass one end of a [Unix.socketpair] served by their fake server. *)

val pool_via :
  read_only:bool ->
  Nl_rt_eio.sw ->
  Nl_rt_eio.net ->
  Nl_rt_eio.clock ->
  (unit -> Nl_rt_tds.Tds_conn.transport) ->
  config ->
  int ->
  (pool, error) result
(** {!pool} whose connections (the first [n] and every reconnection) each call the function once. *)

val broken : conn -> bool
(** The session is closed or failed. *)
