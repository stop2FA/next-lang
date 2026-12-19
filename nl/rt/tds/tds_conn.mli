(* one TDS 7.4 connection over an Eio flow -- PRELOGIN, optional TLS inside PRELOGIN packets, LOGIN7,
   then requests with the client states of MS-TDS 3.2.5 (Logged In, Sent Client Request, Sent Attention, Final). *)

type transport =
  | Fd of Unix.file_descr  (** an already-connected stream socket (tests: one end of a [Unix.socketpair]); [connect]
                               takes ownership and closes it on every failure path and on [close] *)
  | Net of string * int
      (** host and port, resolved and connected with [Eio.Net] inside the [login_timeout_s] window; any resolve or
          connect failure is [Error (Transport _)]. Untested: no test opens a socket to any host, localhost
          included. *)

type config = {
  tls : Tds_tls.mode;  (** [Strict] (TDS 8) is not supported: [connect] answers [Error (Tls _)] *)
  trust : Tds_tls.trust;
  login : Tds_login7.login;
  packet_size : int;  (** the packet size used before the server's ENVCHANGE 4; 512..32767 *)
  login_timeout_s : float;  (** bound on the whole PRELOGIN + TLS + LOGIN7 exchange *)
}

type reply = {
  columns : Tds_tokens.column list;  (** the columns of the LAST COLMETADATA (NoMetaData [[]] is ignored) *)
  rows : string option list list;  (** every ROW / NBCROW of the reply, decoded by [Tds_values.decode] *)
  count : int64 option;  (** [Tds_tokens.final_count]: [None] without a count-bearing DONE / DONEINPROC *)
  messages : Tds_tokens.msg list;  (** every INFO and ERROR, in arrival order *)
  result_sets : int;  (** number of non-empty COLMETADATA tokens; the caller refuses more than one *)
  sets : (Tds_tokens.column list * string option list list) list;
      (** every non-empty COLMETADATA with the rows that follow it, in arrival order (a set may have
          no rows); [Nl_rt_mssql.fetch] reads it for a [read-flat-query] only *)
}

type error =
  | Transport of string  (** EOF, socket error, timeout, or a connection already closed / broken *)
  | Server of Tds_tokens.msg  (** the ERROR token of a failed login or request (rule under [execute]) *)
  | Protocol of string  (** malformed or unexpected server data, "busy", "cancelled", "reset not acknowledged" *)
  | Tls of string  (** encryption negotiation, certificate or record failure *)

type session
(** The flow, the TLS state when every byte is encrypted, a plaintext input buffer, the negotiated packet size, the
    transaction descriptor, the reset-pending flag and the 3.2.5 state. One request at a time. *)

val connect :
  sw:Eio.Switch.t -> net:_ Eio.Net.t -> clock:_ Eio.Time.clock -> transport -> config -> (session, error) result
(** [~clock] bounds the login ([login_timeout_s]; expiry is
    [Error (Transport "login timeout")]) and [cancel] (5 s). 3.2.5.2/3.2.5.3: sends PRELOGIN with
    [Tds_tls.client_encryption], negotiates with [Tds_tls.negotiate]; for [`Login_only] / [`Full] runs the TLS
    handshake with each flight in 0x12 packets (peer name: the host for [Net], none for [Fd]); sends LOGIN7
    encrypted when TLS was negotiated. [`Login_only]: the LOGIN7 message alone is encrypted, the reply and
    everything after are clear. [`Full] (client [Required], or client [Login_only] with server ON or REQ): every later
    byte travels as TLS records on the raw flow ([Login_only] gets [`Login_only] from a server answering OFF and
    [`Full] from ON or REQ; a server answering NOT_SUP is
    [Error (Tls "server refused encryption; use Off for a clear-text login")], so LOGIN7 is never sent in clear
    text under [Login_only]). Client [Off] sends ENCRYPT_NOT_SUP and never encrypts; a server
    answering REQ is [Error (Tls "server requires encryption; use Required")]. Bytes the server sent in clear text
    after its last handshake flight are [Error (Tls "unexpected plaintext after the TLS handshake")], never read as
    session data. The RNG is seeded by the library when no default generator is installed. The login reply must
    carry LOGINACK; an ERROR token is [Error (Server msg)]; ENVCHANGE 20 (routing) is
    [Error (Protocol "routing is not supported")]; ENVCHANGE 4 is adopted (outside 512..32767 is
    [Error (Protocol _)]). Every server packet after the PRELOGIN request, the TLS flights excepted, must be of
    type 0x04 ([Error (Protocol "unexpected packet type 0xNN")]). On any [Error] the flow is closed. *)

val execute :
  session ->
  [ `Batch of string | `Rpc of string * (string * Tds_types.sqltype * Tds_types.value) list ] ->
  (reply, error) result
(** Sends one SQLBatch ([Tds_batch.encode]) or sp_executesql RPC ([Tds_rpc.encode_execute_sql]) with the current
    transaction descriptor, the RESETCONNECTION bit (0x08) on the first packet when a [reset] is pending, and reads
    the whole response: messages are read until a DONE without DONE_MORE (at most 65536 packets in all, else
    [Protocol "message too long"]; at most 256 MiB of payload, else [Protocol "response too large"]; each packet's
    Length at most the negotiated packet size, else [Protocol "packet length N exceeds the packet size M"]; each
    packet of type 0x04, else [Protocol "unexpected packet type 0xNN"]). [Protocol "busy"] while another request is
    in flight (including one whose executing fiber was cancelled and not yet [cancel]led). ENVCHANGE 4 / 8 / 9 / 10
    / 18 update the packet size, the descriptor and the reset flag (18 also zeroes the descriptor: the reset ended
    any transaction); they are applied from every message that parses, a cancelled one included. A reset request
    answered without ENVCHANGE 18 is [Protocol "reset not acknowledged"] and closes the session
    ([broken] true: its server state is unknown). Error rule, in order: the first ERROR token with class >= 11 is
    [Server] (class <= 10 is informational and only listed in [messages]); otherwise, when any DONE, DONEPROC or
    DONEINPROC carries DONE_ERROR 0x02 or DONE_SRVERROR 0x100, the first ERROR is [Server] ([Protocol] when there
    is none); otherwise a value [Tds_values.decode] refuses is [Protocol]. A [cancel] during the call makes it
    [Protocol "cancelled"] once DONE_ATTN arrives; a cancelled request that carried RESETCONNECTION re-arms the
    reset for the next request. Transport, TLS and framing failures mark the session broken and close it. *)

val cancel : session -> unit
(** 2.2.1.7 / 3.2.5.9: no-op unless a request is in flight; else sends ATTENTION (0x06, empty) and, under
    [Eio.Cancel.protect] with a 5 s deadline, waits for the reading [execute] (another fiber) to consume the reply
    up to DONE_ATTN, or reads and discards it itself when no fiber is reading (ENVCHANGEs in the discarded reply
    are still applied). The session enters Sent Attention before the ATTENTION is written, so a reply that completes
    meanwhile is still read on to DONE_ATTN and a concurrent [execute] is [busy]. On timeout or failure the session
    is closed and broken.

    DONE_ATTN recognition: a message whose tokens parse must hold a DONE with status bit 0x20. A message that does
    not parse (its ROWs' COLMETADATA came in an earlier, already consumed message) counts only when its last 13
    bytes parse as one DONE (0xFD) with DONE_ATTN and without DONE_MORE, and the bytes before them either parse or
    fail only for that missing COLMETADATA. Failure mode: a non-conforming server whose message ends in value bytes
    that happen to read as such a DONE would be taken as acknowledged, and the following reply would be attributed
    to the next request. *)

val reset : session -> unit
(** The next request carries RESETCONNECTION (2.2.3.1.2) in its first packet and must be answered with ENVCHANGE 18. *)

val set_tx : session -> int64 -> unit
(** The transaction descriptor sent in ALL_HEADERS (0 = autocommit); ENVCHANGE 8/9/10/18 also set it. *)

val close : session -> unit
(** Shuts down and closes the flow (no TLS close_notify); idempotent; [broken] is true afterwards. Later calls are
    [Error (Transport _)]. *)

val broken : session -> bool
(** True after [close], a transport, TLS or framing failure, or a failed [cancel]. *)
