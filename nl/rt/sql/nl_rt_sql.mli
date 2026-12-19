(** The IO half of typed SQL: connections, pools, [fetch], [exec] and [transaction] over pgx through the
    owned Io of {!Nl_rt_sql_io}, the shims behind [nl/prelude/sql.nli]. Every pgx call runs under
    [Eio_unix.run_in_systhread], so it must be called inside [Eio_main.run]. Connecting passes host, port, user,
    password and database to pgx explicitly, so pgx never reads [PG*] from the environment; TCP only. SIGPIPE is
    ignored from module initialisation on (a write to a dropped socket is an error, not a kill).
    Transport is clear text ([~ssl:`No]; TLS is not supported). Every connection sends [SET DateStyle = ISO] after
    connecting.

    Cancellation: the cleanup halves ([ROLLBACK] after a failed or raising callback, [Pgx.close]
    of a socket, the pool's return of a slot) run under [Eio.Cancel.protect], so a fiber cancelled inside
    {!transaction} or {!with_conn} still rolls back, closes the socket and gives its slot back. [Nl_rt_sql_io.M.t] is
    abstract (no fd to close directly), so the socket is closed by its [close] under [Cancel.protect]. A
    [COMMIT] refused at submission by a cancelled fiber was never sent: the transaction is rolled back (protected)
    and the cancellation propagates. *)

type conn
(** One connection, or the handle a {!transaction} lends its callback (same socket and statement cache).
    Prepared statements are cached per connection by query text and named [nl_<n>]. An operation on a
    closed handle is [Connection "closed"] ([Connection "transaction ended"] for a transaction's handle
    after its callback), on a handle in use (a transaction's outer connection during the callback) is
    [Connection "busy"], and on a connection whose socket failed is [Connection "broken"]. *)

type pool
(** [n] connections behind an [Eio.Semaphore] and an [Eio.Mutex]-guarded free list. *)

type config
(** Host (a name or address), port, user, password, database. *)

type error = Nl_rt.Sql.error = Connection of string | Query of string * string | Decode of Nl_rt.Sql.decode_error
(** [Query (sqlstate, message)]; the runtime's own refusals use codes [nl/…]. *)

type 'c write_error = 'c Nl_rt.Sql.write_error = Conflict of 'c | Check of string | Foreign_key of string | Not_null of string | Failed of error
type 'e tx_error = 'e Nl_rt.Sql.tx_error = Rolled_back of 'e | Tx_failed of error
type 'e pooled = 'e Nl_rt.Sql.pooled = Pool_error of error | Returned of 'e

val make_config : host:string -> port:int -> user:string -> password:string -> database:string -> config
(** [password] is the [Secret.t]; it is revealed only inside {!connect}. *)

val config_of_with :
  getenv:(string -> string option) -> under_test:bool -> Nl_rt.Deploy.settings -> (config, Nl_rt.Deploy.error) result
(** [Sql.config-of] over a lookup and the test mark: [Nl_rt.Deploy.check], then {!make_config}.
    Refusals, in order: [available = false] is
    [Unavailable env_name] (checked before any field is read: a [no-<env>] entry's fields are empty); [under_test]
    with [env_name <> "test"] is [Under_test env_name]; [getenv password_env] unset or empty is
    [Password_unset password_env]. Otherwise {!make_config} from the settings' fields. The password is never in an
    error, and nothing connects. *)

val config_of : Eio_unix.Stdenv.base -> Nl_rt.Deploy.settings -> (config, Nl_rt.Deploy.error) result
(** {!config_of_with} with [Sys.getenv_opt] and [Nl_rt.Deploy.marked] over [Nl_rt.under_test ()] (the in-process mark or
    an inherited [NL_TEST_CHILD=1]); the env is the capability token only (Eio's
    Stdenv has no environment accessor), as [Nl_rt_eio.local_zone_opt]. *)

val connect : Nl_rt_eio.net -> config -> (conn, error) result
(** The [Nl_rt_eio.net] argument of [connect*] and [pool*] is a capability token only: the pgx Io opens the socket itself.
    Any failure (resolution, refusal, authentication) is [Connection msg]. *)

val connect_read_only : Nl_rt_eio.net -> config -> (conn, error) result
(** {!connect}, then [SET default_transaction_read_only = on]: a write through it is [Query ("25006", _)]. *)

val close : conn -> unit
(** Closes the socket (under [Eio.Cancel.protect]) and drops the statement cache; idempotent, never fails. On a
    transaction's handle it only ends the handle. *)

val fetch : conn -> ('p, 'r, unit) Nl_rt.Sql.query -> 'p -> ('r list, error) result
(** Prepare (cached), bind the parameters in [$N] order, decode every row; the first decode error is
    [Decode e]. A server error is [Query (code, msg)], a socket failure [Connection msg] (and marks the
    connection broken; a cached statement the server reports as [26000] or [0A000] is dropped and prepared
    again on the next call), a parameter name the params function did not give [Query ("nl/param", _)]. *)

val fetch_first : conn -> ('p, 'r, unit) Nl_rt.Sql.query -> 'p -> ('r option, error) result

val exec : conn -> ('p, 'r, 'c Nl_rt.Sql.write) Nl_rt.Sql.query -> 'p -> ('r list, 'c write_error) Nl_rt.Outcome.t
(** [Done rows] (the [returning] rows; pgx discards the command tag); [Refused e] for a server error
    (mapped by {!write_error_of_response}), for a socket failure during prepare ([Failed (Connection _)]) and
    for a refused handle; [Unknown (Failed (Connection msg))] for a socket failure after the prepare (Bind,
    Execute and Sync are flushed together: the statement may have run); [Unknown (Failed (Decode e))] for a
    decode error of a [returning] row (the statement ran, so outside a transaction the write took
    effect; retry it only under an idempotency key). *)

val transaction : conn -> (conn -> ('a, 'e) result) -> ('a, 'e tx_error) Nl_rt.Outcome.t
(** [BEGIN]; the callback gets a fresh handle over the same socket, dead after the callback.
    - [Done a]: the callback returned [Ok a] and [COMMIT] succeeded.
    - [Refused (Rolled_back e)]: the callback returned [Error e]; rolled back.
    - [Refused (Tx_failed err)]: [BEGIN] failed, [ROLLBACK] failed (the connection is then broken), the
      server refused [COMMIT] (e.g. a deferred constraint: a deferred UNIQUE violation is [Tx_failed (Query ("23505", _))],
      not a [Conflict]), the handle was refused, the call was nested
      ([Query ("nl/nested", _)], no savepoints), or the callback returned [Ok] after a server error had
      aborted the transaction (the server would turn [COMMIT] into a silent rollback): rolled back,
      [Query ("25P02", _)].
    - [Unknown (Tx_failed (Connection m))]: the socket failed during [COMMIT]; the commit is in doubt.
    A callback exception rolls back and is re-raised. *)

val pool : Nl_rt_eio.net -> config -> int -> (pool, error) result
(** [n] (>= 1) connections up front; a failure closes those already made and is the result. *)

val pool_read_only : Nl_rt_eio.net -> config -> int -> (pool, error) result

val pool_lazy : Nl_rt_eio.net -> config -> int -> (pool, error) result
(** [n] (>= 1) slots, none connected: each connects when [with_conn] first takes it (a failed
    connect is [Pool_error err] and the slot stays empty, so the next take tries again). Nothing connects here. *)

val pool_read_only_lazy : Nl_rt_eio.net -> config -> int -> (pool, error) result

val with_conn : pool -> (conn -> ('a, 'e) result) -> ('a, 'e pooled) result
(** Waits for a slot, lends a fresh handle over a pooled connection (dead after the callback), and takes it back unless it is broken or closed (then the slot
    reconnects on its next acquisition; a failed reconnect is [Pool_error err]). The callback's [Error e]
    is [Error (Returned e)]; a callback exception closes the connection and is re-raised. *)

val close_pool : pool -> unit
(** Closes every idle connection; a lent one is closed when it comes back; [with_conn] afterwards is
    [Pool_error (Connection "pool closed")]. *)

val exec_count : conn -> ('p, 'r, 'c Nl_rt.Sql.write) Nl_rt.Sql.query -> 'p -> (int, 'c write_error) Nl_rt.Outcome.t
(** {!exec} answering the server's row count from the command tag, cleared before the execute:
    [Done n] for an [INSERT]/[UPDATE]/[DELETE]/[MERGE] tag ending in [n], [Unknown (Failed (Query ("tag", t)))] for
    any other tag [t] ([""] when none); refusals and transport failures as {!exec}. *)

val exec_batch : conn -> string -> (int option, error) result
(** OCaml only (no nl val): the text as one simple query (several statements allowed), run OUTSIDE
    any nl transaction wrapper: it opens none itself, so the migrate CLI wraps a file through {!transaction}. The tag is
    cleared first; [Ok (Some n)] when the last command tag counts ({!count_of_tag}), [Ok None] for any other tag or none
    (e.g. [CREATE TABLE]); an ErrorResponse is [Error (Query (code, message))]; a transport failure is
    [Error (Connection _)] and breaks the connection. A multi-statement simple query runs as one implicit transaction,
    so a statement that refuses a transaction block ([create index concurrently], [vacuum]) fails when the text holds
    another statement; the migrate tool's [`Nontx] refusal is the guard. A text with no statement (whitespace,
    comments and [;] only, by {!Nl_rt.Sql.tokens}) is refused before anything is sent:
    [Error (Query ("nl/empty", "no statement"))] (Postgres would answer it with EmptyQueryResponse, and pgx returns there
    without reading the ReadyForQuery after it, leaving the session one reply behind). *)

(** Exposed for tests. *)

val count_of_tag : string -> int option
(** [Some n] for a tag whose verb is [INSERT], [UPDATE], [DELETE] or [MERGE] and whose last field is the digits [n]. *)

val last_tag : conn -> string option
(** The last command tag read on this connection's socket. *)

val returned : ('r list, Nl_rt.Sql.decode_error) result -> ('r list, 'c write_error) Nl_rt.Outcome.t
(** {!exec}'s classification of its decoded [returning] rows: [Done rows], or [Unknown (Failed (Decode e))]. *)

val protected_systhread : label:string -> (unit -> 'a) -> 'a
(** [Eio_unix.run_in_systhread] under [Eio.Cancel.protect]: every cleanup half ([ROLLBACK], closing the socket) runs
    through it, so a cancelled fiber still sends them. *)

(** The SQLSTATE mapping, exposed for tests. *)

val error_of_response : Pgx.Error_response.t -> error
(** [Query (code, message)]. *)

val write_error_of_response : (string -> 'c option) -> Pgx.Error_response.t -> 'c write_error
(** [23505] and [23P01] (exclusion violation) → [Conflict c] when the decoder knows the constraint ([n] field), else
    [Failed (Query _)]; [23514] → [Check n]; [23503] → [Foreign_key n]; [23502] → [Not_null c] (the [c] field); any other code
    → [Failed (Query (code, message))]. *)
