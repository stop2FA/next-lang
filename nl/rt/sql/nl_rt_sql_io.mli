(** The pgx instance behind {!Nl_rt_sql}, a twin of pgx_unix's [Simple_thread] Io
    whose in_channel keeps the payload of the last CommandComplete it read (the server's command tag). *)

type in_channel = {
  ic : Stdlib.in_channel;
  oc : Stdlib.out_channel;
  mutable saw_c : bool;
  mutable tag : string option;
  mutable replay : string;
  mutable rpos : int;
}
(** [oc]: the out_channel [open_connection] returned with it, over the same fd ({!Nl_rt_sql.close}
    closes it); [saw_c]: the last type byte read was ['C']; [tag]: the last CommandComplete payload, NUL stripped;
    [replay], [rpos]: the bytes pgx reads before the socket's, a synthetic AuthenticationOk then
    every message the startup buffered up to and including ReadyForQuery, and the read position in them. *)

val inject : (Unix.file_descr * Unix.file_descr) option ref
(** Tests only: the next [open_connection] takes this (read fd, write fd) pair instead of a socket and resets it to
    [None]; for one socket pass the same fd twice ([Nl_rt_sql.close] closes it once: when pgx's own close succeeds its
    [close_in] closes the fd and [close_channel] closes nothing, skipping on the [Sys_error] of [descr_of_in_channel]; on a
    failed Terminate flush it closes the fd through the out_channel). *)

val inject_only : bool ref
(** Tests only, default [false]: while set, an [open_connection] with no [inject] pending raises
    [Failure "Nl_rt_sql_io: inject_only set and no injected connection"] (a [Connection] error through the connect)
    before any name lookup or socket. A test sets it and restores it around each fake. *)

val scram_fixed : (string * string) option ref
(** Tests only, default [None]: [Some (username, client nonce)] fixes the SCRAM client-first
    message for the RFC 7677 vector row. Read only while {!inject_only} is set and ignored otherwise, so a production
    program can never fix its nonce; production sends an empty username (as libpq does) and 18 random bytes from
    [Mirage_crypto_rng] after [Nl_rt_tls.ensure_rng]. *)

val with_credentials : user:string -> database:string -> password:string -> (unit -> 'a) -> 'a
(** [with_credentials ~user ~database ~password f] runs [f] with the credentials the calling
    systhread's [open_connection] uses for the startup exchange, removed afterwards on every path. Call it inside the
    systhread that runs [M.connect]: the table is keyed by [Thread.id]. *)

val credentials_pending : unit -> int
(** Tests only: the number of credential entries still in the table (0 outside a connect). *)

val take_opened : unit -> in_channel option
(** The channel the calling systhread's last [open_connection] made, removed from the table; read right after [M.connect]. *)

module M : Pgx.S with type 'a Io.t = 'a
(** [open_connection] performs the v3 startup itself (StartupMessage; trust, md5 or
    SCRAM-SHA-256 with no channel binding; every message up to ReadyForQuery buffered), swallows pgx's own
    StartupMessage and replays AuthenticationOk plus the buffer, so pgx 2.2's auth arms are never reached (the replay
    is coupled to pgx 2.2: nl_rt.opam pins it). Refused, each a [Failure] with a secret-free text: a NUL in the user
    or database (before the StartupMessage, so nothing is written at all); then, before any reply is written, cleartext
    password, Kerberos, crypt, SCM, GSSAPI, SSPI, a SASL list without [SCRAM-SHA-256], an unknown request, a
    server-first with [m=] or whose first three attributes are not [r], [s], [i], a server nonce that does not extend
    the client's, a malformed salt, an iteration count that is not plain decimal digits within 1..1000000, any message
    but SASLFinal after the client-final, any authentication request but AuthenticationOk after SASLFinal, more than 1
    MiB buffered before ReadyForQuery. The one exception is a server signature mismatch (a server-final [e=] included):
    the server-final follows the client-final by protocol, so that refusal comes after the client-final was written.
    An ErrorResponse before ReadyForQuery raises [Pgx.PostgreSQL_Error] with its SQLSTATE. The
    socket is registered for {!take_opened} before the exchange, so a refused startup's socket is closed. *)
