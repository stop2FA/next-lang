(** The [Web] prelude module's runtime: an HTTP/1.1 server half over Eio, ocaml target only, with no HTTP library: the
    wrapper reads the head, owns the body framing and writes the responses itself. A program sees {!request} and
    {!response} as opaque values through accessors; every request-derived string is request text ([Req.text], a string
    at run time). One per-connection wrapper ({!serve_flow}) reads a [Buf_read] bounded at {!header_bound} bytes;
    {!serve} and {!serve_stdio} reuse it. Nothing here opens a connection on its own: {!serve} listens only when a
    program calls it. *)

type meth = Get | Head | Post | Put | Patch | Delete | Options | Other of string [@@warning "-37"]
(** A request method; [Other] carries any other token (TRACE, CONNECT, an extension) as request text. *)

type request = private {
  meth : meth;
  target : string;
      (** the request-line target as received, before any decoding: a trailing [/], an interior [//], [%XX] escapes
          and the [?query] kept ([*] for [OPTIONS *]) *)
  host : string;  (** lower-cased, port stripped, IPv6 brackets removed; [""] for an HTTP/1.0 request with no Host *)
  path : string list;  (** split on [/] before percent-decoding, each segment decoded; empty segments dropped *)
  query : (string * string) list;  (** decoded, [+] is a space; repeats kept in order *)
  headers : (string * string) list;  (** names lower-cased; repeats kept in order *)
  body : string;  (** whole, at most the [max_body] the server was given *)
  empty_segment : bool;
      (** the target's path held an empty segment besides the leading one (an interior [//] or a trailing [/]; the
          root [/] alone is not one), which [path] dropped; [Route.dispatch] answers such a request 404 [no-route],
          plain handlers see only [path] *)
}
(** A parsed request. Every string in it is request text. Private: only {!parse_request} (and the server) builds one,
    so its invariants hold; [Route.dispatch] reads the fields directly. *)

type response = private { status : int; mime : string; headers : (string * string) list; body : string }
(** A response: [mime] is the content type ([""]: none sent); [headers] are extra, in order. Private:
    only the constructors below build one, so its status and header bytes are checked there;
    the writer re-checks them anyway (see {!serve_flow}). *)

type handler = request -> response

type form_error = Wrong_type | Bad_escape of int [@@warning "-37"]
(** {!form}'s refusals: the content type is not [application/x-www-form-urlencoded]; a [%] at this byte offset of the
    body is not followed by two hex digits. *)

val header_bound : int
(** 65536: the [Buf_read] bound, so the request line plus the headers of one request fit in 64 KiB; beyond, the
    connection is answered 431 and closed. *)

val default_max_body : int
(** 1 MiB. *)

(** The HTTP/1.1 reader pieces {!serve_flow} is built from, shared with the client half. A
    [Buf_read.t] here is one bounded at {!header_bound}. A malformed message raises [Refuse status]; EOF part-way
    through one raises [Truncated] (the server answers both 400 alike). Each reader also passes on the source flow's
    [Eio.Io] and [Eio.Cancel.Cancelled]; {!take_exact} and {!read_chunked} never raise
    [Eio.Buf_read.Buffer_limit_exceeded], {!crlf_line}, {!head_line} and {!head_fields} can. *)
module Wire : sig
  exception Refuse of int
  (** A message refused with this status: 400 malformed, 413 over [max_body], 431 head over {!header_bound}. *)

  exception Truncated
  (** EOF inside a line, a fixed-length body or a chunked body. *)

  val header_bound : int
  (** {!Nl_rt_web.header_bound}: 65536, the bound on a head (start line plus fields, CRLFs included). Raises nothing. *)

  val default_max_body : int
  (** {!Nl_rt_web.default_max_body}: 1 MiB. Raises nothing. *)

  val is_tchar : char -> bool
  (** An RFC 9110 [tchar] (a token byte). Raises nothing. *)

  val server_owned : string list
  (** The lower-case header names the writer owns: [content-length], [transfer-encoding], [connection]. Raises nothing. *)

  val header_byte_ok : char -> bool
  (** Not CR, LF or NUL (a byte allowed in a header value the writer emits). Raises nothing. *)

  val crlf_line : Eio.Buf_read.t -> string
  (** One CRLF-terminated line without its CRLF. Raises [Refuse 400] (bare LF, CR or NUL inside), [Truncated] (EOF
      inside), [End_of_file] (EOF before any byte), [Eio.Buf_read.Buffer_limit_exceeded] (over the bound). *)

  val trim_ows : string -> string
  (** Drops leading and trailing spaces and tabs. Raises nothing. *)

  val rtrim_ows : string -> string
  (** Drops trailing spaces and tabs. Raises nothing. *)

  val head_line : used:int ref -> Eio.Buf_read.t -> string
  (** The bounded line counter: {!crlf_line}, its bytes added to [used]; [Refuse 431] once [used] passes
      {!header_bound}; otherwise {!crlf_line}'s exceptions. *)

  val header_field : string -> string * string
  (** [name: value] split, the value OWS-trimmed, the name as received. Raises [Refuse 400] (no colon, a name that is
      not a token, a CTL other than tab or DEL in the value). *)

  val head_fields : ?max_fields:int -> used:int ref -> Eio.Buf_read.t -> (string * string) list
  (** The field lines up to the empty line, via {!head_line} and {!header_field}, in order: names as received (not
      lowercased), duplicates kept. Raises [Truncated] (EOF before the empty line; never [End_of_file]),
      [Refuse 431] (more than [max_fields], default unbounded, or over the bound), and their other exceptions. *)

  val take_exact : Eio.Buf_read.t -> int -> Buffer.t -> unit
  (** Exactly [n] bytes appended to the buffer, in pieces of at most 32 KiB. Raises [Truncated] (EOF first). *)

  val read_chunked : max_body:int -> Eio.Buf_read.t -> Buffer.t -> unit
  (** A chunked body (RFC 9112 7.1) appended to the buffer, trailers (at most {!header_bound} bytes) dropped; size
      line at most 1 KiB. Raises [Refuse 400] (malformed), [Refuse 413] (a chunk or the total over [max_body]),
      [Truncated] (EOF before the last chunk's trailers end). *)
end

val default_max_connections : int
(** [serve]'s [?max_connections] when omitted: 1024. *)

val default_backlog : int
(** [serve]'s [?backlog] when omitted: 128, the listen backlog it always passes to {!Nl_rt_eio.listen} (whose own
    default, 16, stays [Eio.Net.listen]'s). *)

(** {1 Accessors (the nl surface)} *)

val method_of : request -> meth
val host_of : request -> string
val host_opt : request -> string option
(** The gate on the host, checked here: [Some host] when it is dot-separated non-empty labels whose bytes are [a-z],
    [0-9], [-], [_] or [~] (no empty label: never [.], [..], [a..b] or a leading dot), or (an IPv6 literal) it holds a
    [:] and every byte is [a-f], [0-9], [.] or [:]. The parser admits nothing else, so from the server only an
    HTTP/1.0 request with no Host is [None]. *)

val path_of : request -> string list
val query_of : request -> (string * string) list
val header_opt : request -> string -> string option
(** The first value of the header, the name compared case-insensitively. *)

val header_all : request -> string -> string list
(** Every value of the header in arrival order, the name compared case-insensitively; [[]] when absent.
    Its head is {!header_opt}'s value. *)

val body_of : request -> string

val target_of : request -> string
(** The request-line target as received (the [target] field): [path_of] and [query_of] are its decoded parts. *)

val to_ui_method_opt : meth -> Nl_rt.Ui.meth option
(** [Options] and [Other _] have no [Ui.method]. *)

val status_of : response -> int
val mime_of : response -> string
val headers_of : response -> (string * string) list
val response_body_of : response -> string

(** {1 Responses} *)

val json : int -> string -> response
(** [application/json]. A status outside 200..599 aborts (every constructor; an interim 1xx is never a final
    answer). *)

val text : int -> string -> response
(** [text/plain; charset=utf-8]. *)

val empty : int -> response
(** No content type, no body. *)

val not_found : response
(** 404, text ["not found"]. *)

val bad_request : string -> response
(** 400 with the given text. *)

val respond : int -> string -> string -> response
(** [respond status mime body]: any status in 200..599 (outside aborts, as every constructor), the reason phrase from
    the server's table ([""] for an unlisted status); a [mime] holding CR, LF or NUL aborts (the {!with_header} value
    rule), [""] sends no content type. *)

val with_header : string -> string -> response -> response
(** Adds a header after the others. [content-type] replaces the mime. A name that is not an RFC 9110 token, a value
    holding CR, LF or NUL, or the names [content-length], [transfer-encoding] and [connection] (the server writes those)
    abort. *)

(** {1 Parsing (exposed for tests)} *)

val pct_decode : plus:bool -> string -> (string, int) result
(** Percent-decoding; [plus] turns [+] into a space (query and form; a path keeps it). [Error i]: the [%] at byte [i]
    is not followed by two hex digits. *)

val normalise_host : string -> string option
(** Lower-cased, [:port] stripped, one trailing dot stripped, [[v6]] unbracketed; [None] when malformed (a bad port,
    an unclosed bracket, a byte outside the host set, an empty label left after the one-dot strip, a bracketed literal
    without [:]). *)

val parse_target : meth -> string -> (string list * (string * string) list) option
(** The origin-form request target into path segments and query pairs; [None] (a 400) for a bad escape, a NUL,
    a decoded [.] or [..] segment, a decoded segment holding [/] ([%2F]: the split is before the decode),
    or a target not starting with [/] (an [OPTIONS *] is the empty path). *)

val parse_request :
  meth:meth -> target:string -> http11:bool -> headers:(string * string) list -> body:string -> request option
(** A request from its parts, headers as received (names are lower-cased here); [None] is a 400: {!parse_target}
    refused, the Host header is missing on HTTP/1.1, repeated, or malformed. *)

val form : request -> ((string * string) list, form_error) result
(** The body as [application/x-www-form-urlencoded] ([Wrong_type] for any other content type): pairs split on [&],
    each on its first [=] (none: an empty value), [+] a space, [%XX] decoded; empty pieces skipped. *)

val by_host : (string * handler) list -> handler -> handler
(** The handler whose host equals the request's normalised host (the table's hosts are normalised the same way;
    first match wins), else the default. A table host that does not normalise aborts at construction. *)

(** {1 Routes} *)

type arm = Arm : ('p, 'r, Nl_rt.Req_json.t) Nl_rt.Route_ui.t * (request -> 'p -> 'r) -> arm
(** [Route.arm]: a route and its handler. *)

type conflict = Same_shape of string * string
(** [Route.conflict]: two arms of one method whose patterns have one shape (the same literals in the same places,
    parameters anywhere), named ["POST /todos/:id"]. *)

val arm : ('p, 'r, Nl_rt.Req_json.t) Nl_rt.Route_ui.t -> (request -> 'p -> 'r) -> arm

val dispatch : arm list -> (handler, conflict) result
(** The handler of the arms, or the first conflict. A request is matched by path first: the arms whose pattern
    has its segment count and whose literals equal its segments; among those, the arms of its method (HEAD takes a HEAD
    arm, else the GET arm, the body dropped and Content-Length kept), the best by literal-before-parameter compared
    left to right. Answers, every error body [["Route-error","<code>","<text>"]] ({!Nl_rt.Route_core.error_json}):
    no arm has the path 404 [no-route]; the path's arms lack the method (OPTIONS and other methods included) 405
    [method-not-allowed] with [Allow]; a POST, PUT or PATCH route without [Content-Type: application/json] 415
    [unsupported-media]; a path field also in the query or the body, a body that is not a JSON object, a member of the
    wrong JSON type, or the params decoder refusing 400 [bad-params] with its message (never request text); else the
    handler's reply as [application/json] 200. A handler exception is the server's 500 ({!serve_flow}): dispatch does
    not catch it. The query of a POST, PUT or PATCH route is not read (but a path field in it is a 400). *)

(** {1 Serving} *)

val with_request_boundary : (unit -> 'a) -> 'a
(** [with_request_boundary f] runs [f ()] with the serving mark that {!serve_flow} binds around every handler, for an
    OCaml host that serves requests itself. Inside it, in the calling fiber and the fibers it forks, {!Nl_rt.abort}
    raises [Nl_rt.Aborted msg] instead of printing and exiting 2 (03 §6.2); the host catches it and answers the
    request. It catches nothing itself: [f]'s value or exception passes through unchanged. It does not reach another
    domain ([Eio.Domain_manager.run], a [Par] pool, a systhread) nor a module emitted without [--allow-runtime] (its
    inlined [Nl_rt] is its own). Linking this library also installs guard poisoning: an abort unwinding
    [Nl_rt.Guard.with_lock] poisons that guard, and a later lock raises [Nl_rt.Aborted Nl_rt.Guard.poisoned_message]
    here (exits 2 outside a boundary); a host that would rather restart then can match that message. Nests. Outside an
    Eio fiber it raises [Invalid_argument] without running [f]. *)

val serve_flow :
  ?max_body:int ->
  ?on_error:(string -> unit) ->
  ?test_mark:(unit -> bool) ->
  Eio.Flow.source_ty Eio.Resource.t -> Eio.Flow.sink_ty Eio.Resource.t -> handler -> unit
(** One connection: requests are read from the source and answered on the sink in order, HTTP/1.1 keep-alive and
    pipelining (the next request starts where the body ended), until the client closes, asks to close
    ([Connection: close]; HTTP/1.0 always closes), or a refusal closes it; then it returns (the caller closes the
    flows).

    The head: lines end in CRLF only; blank lines before the request line are skipped; the request line is exactly
    [method SP target SP HTTP/1.1] (or [HTTP/1.0]) with a token method and a target of visible bytes; a header is
    [token ":" value] with OWS trimmed and no control byte but HTAB in the value. The framing: exactly one
    [Content-Length] of decimal digits, or exactly one [Transfer-Encoding] equal to [chunked] (case-insensitively),
    never both; neither is an empty body. A chunked body: a chunk size of 1 to 16 hex digits (leading zeros allowed),
    an optional [;extension] (ignored), CRLF, the data, exactly CRLF; trailers up to the empty line are read and
    dropped (at most {!header_bound} bytes). [GET], [HEAD], [DELETE] and [OPTIONS] may not frame a body.

    Refusals, each answered before any handler runs and followed by a lingering close (the send side is shut, then
    at most {!header_bound} bytes of unread input are read and dropped, so a TCP peer reads the status rather than a
    reset): a head over {!header_bound} bytes 431; anything above malformed, a bare LF, a CR or NUL inside a line, or
    {!parse_request} refusing 400; a Content-Length over [max_body] (default {!default_max_body}) or a chunk or chunk
    total over it 413; a body shorter than its framing when the client closes 400 (no read timeout: a client that
    stops sending and keeps the connection open is not answered).

    A handler exception (other than cancellation) is a 500 with an empty body and one [on_error] call with the
    exception's constructor name only, never its payload or any request text (default: one stderr line); the
    connection stays open per keep-alive. An [Nl_rt.abort] inside the handler (the handler's fiber and the fibers it
    forks) raises [Nl_rt.Aborted] instead of exiting: the abort ends the request, not the process. It is answered
    500 with an empty body and a lingering close, its message printed to stderr and [on_error "Aborted"] called;
    inside an [nl test] child ([Nl_rt.under_test]) the [Aborted] is re-raised after the reply, so the test fails with
    the message. A HEAD response keeps its Content-Length and sends no body; a 204 or 304 has no Content-Length.
    A response whose status is outside 200..599, or whose content type or a header carries CR, LF or NUL, or
    whose header name is not a token (a forged record: the type is private) is never written: it is answered 500
    with an empty body and a lingering close, with [on_error "Bad-response"].
    [Expect: 100-continue] is not answered (the client sends the body after its own timeout). An absolute-form
    target is a 400. [test_mark] (default [Nl_rt.under_test]) is the test mark the abort re-raise reads; unit tests
    pass their own, since the real mark is set only in a forked child. *)

val accept_loop :
  connections:Eio.Semaphore.t -> on_error:(string -> unit) -> pause:(unit -> unit) -> (release:(unit -> unit) -> unit) -> 'a
(** {!serve}'s accept loop, factored so a failing accept is testable without a socket. Before each
    [accept_one ~release] it takes a slot of [connections]; [accept_one] accepts one connection and forks its handler,
    which calls [release] when it ends. When [accept_one] raises (anything but [Eio.Cancel.Cancelled], which releases
    the slot and propagates), the slot is released, [on_error "Accept"] is called and [pause ()] backs off before the
    next accept. Never returns. *)

val serve :
  ?max_body:int ->
  ?on_error:(string -> unit) ->
  ?max_connections:int ->
  ?backlog:int ->
  net:Nl_rt_eio.net ->
  clock:[> float Eio.Time.clock_ty ] Eio.Resource.t ->
  sw:Eio.Switch.t ->
  host:string ->
  port:int ->
  handler ->
  unit
(** Listens on [host:port] (an IP literal; a bad host or a failed bind aborts, as [Eio.Net.listen]) and runs
    {!accept_loop} (default [max_connections] 1024; the listen backlog [backlog], default {!default_backlog})
    with {!serve_flow} per connection, each in its own fiber. A failed accept (EMFILE when the open-files limit
    is reached, ECONNABORTED, ...) is [on_error "Accept"] and a 50 ms back-off on [clock], never the end of the
    server: the open-files limit ([ulimit -n]) must exceed [max_connections] plus the descriptors the program
    holds, or the server stalls at the limit instead. Each connection may hold about 2 x [max_body] (the body
    buffer and its copy) plus the 64 KiB head buffer: about 2 GiB at the defaults. Never returns. *)

val serve_env :
  Eio_unix.Stdenv.base ->
  host:string ->
  port:int ->
  ?max_body:int ->
  ?on_error:(string -> unit) ->
  ?max_connections:int ->
  ?backlog:int ->
  handler ->
  unit
(** {!serve} under a fresh switch over the environment's network: [Web.serve]'s shim. *)

val serve_source_sink :
  Nl_rt_eio.source -> Nl_rt_eio.sink -> ?max_body:int -> ?on_error:(string -> unit) -> handler -> unit
(** {!serve_flow} with the flows first: [Web.serve-flow]'s shim. *)

val serve_stdio : Eio_unix.Stdenv.base -> ?max_body:int -> ?on_error:(string -> unit) -> handler -> unit
(** {!serve_flow} over the environment's stdin and stdout: one connection, for drivers (inetd style). *)
