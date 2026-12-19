(** The [Https] prelude module's runtime: nl's own outbound HTTP/1.1 client half
    over Eio and TLS, ocaml target only. One request per connection ([connection: close], [accept-encoding:
    identity]), no redirects, no keep-alive, no compression, no proxies. The response reader reuses
    {!Nl_rt_web.Wire}. Every send is classified as an {!Nl_rt.Outcome.t}: [Refused] when nothing was written (or the
    method is [GET]/[HEAD]), [Unknown] when a [POST]'s bytes may have reached the server, [Done] for every complete
    response whatever its status. Error strings never hold a header value, the query string or a body byte. *)

(** {1 Origins} *)

type origin
(** An https origin: a lowercased LDH host, a port, and the quotas spent per send (none, one or more). Immutable. *)

val origin_lit : string -> origin
(** [Https.origin]: the literal [https://host[:port]] under {!Https_origin.parse}, then [Domain_name.of_string] and
    [Domain_name.host]. A refusal aborts with [nl: Https.origin: <category>]; the compiler's [Https_check] runs the
    same grammar on the literal, so for a program it accepted this cannot happen. *)

val origin_opt : string -> origin option
(** [Https.origin-of-config?]: the same rules at run time on any string; [None] on a refusal. Raises nothing. *)

val with_quota : origin -> Nl_rt.Quota.t -> int -> origin
(** [with_quota o q n]: [o] spending [n] units of [q] before every send, IN ADDITION to the quotas [o] already
    carries: a send spends them in the order they were added, before DNS, and the first that cannot pay makes it
    [Refused Quota_exhausted] (the earlier ones stay spent, charge before; the later ones are not touched). So a
    callee that re-quotas an origin it was handed still spends the caller's quota. An [n <= 0] aborts (the prelude
    refines it positive). Raises nothing else. *)

val host_of : origin -> string
(** The lowercased host. Raises nothing. *)

val port_of : origin -> int
(** The port (443 when the literal had none). Raises nothing. *)

(** {1 Requests} *)

type request
(** An immutable request: method, origin, percent-encoded path and query, headers in send order, secret headers,
    the body cap and the deadline. The builders are total: a bad path segment or header name is remembered and makes
    {!send} return [Refused (Malformed _)] before anything happens. *)

val get : origin -> string list -> request
(** [GET] of the path segments (each percent-encoded, joined as [/a/b]; [[]] is [/]). A segment [""], ["."],
    [".."] or one holding [/] or [\\] makes the send [Refused (Malformed "path")]. Raises nothing. *)

val head : origin -> string list -> request
(** [HEAD], as {!get}; the response has no body. Raises nothing. *)

val post : origin -> string list -> content_type:string -> string -> request
(** [POST] with the body and its [content-type] (a [content-length] is always sent). Raises nothing. *)

val with_param : string -> string -> request -> request
(** Appends the query pair, name and value percent-encoded ([=] and [&] included). On a {!get_url_opt} request the
    pair follows the URL's own target: [&k=v] when it holds a [?], else [?k=v]. Raises nothing. *)

val get_url_opt : string -> request option
(** [Https.get-url?]: a [GET] of a run-time URL. [None] when any byte is below 0x20 or is DEL
    (checked before parsing); then through [Uri.of_string]: the scheme is [https] (any case), no userinfo, no
    fragment, the host passes {!Https_origin.host_ok} and [Domain_name.host] (an IP literal is [None]), the port is
    1..65535 (default 443; an authority holding [:] whose port [Uri] does not read is [None]). The
    target is [Uri.path_and_query] byte for byte ([/] when empty); a non-empty target that does not
    start with [/] is [None]. The result is an ordinary request (no quota, 1 MiB cap, 30 s). Raises
    nothing. *)

val with_header : string -> string -> request -> request
(** Adds a header, the name lowercased. [content-type] and [user-agent] replace the earlier value; every other name
    appends a field after the earlier ones. A name that is not a token, or one of the owned names [host],
    [content-length], [transfer-encoding], [connection], [accept-encoding], [authorization], [proxy-authorization],
    [cookie] (the compiler refuses these literals; this is the run-time defence) makes the send
    [Refused (Malformed "header")]. A value holding a control byte other than tab (CR, LF and NUL included) or DEL
    is refused the same way at send (the server's field-value rule); values are sent untrimmed. Raises nothing. *)

val with_secret_header : string -> string -> request -> request
(** A header whose value is a [Secret.t] (a string at run time), revealed only when the request bytes are written,
    sent after every plain header. The name and value rules of {!with_header}, except that [authorization],
    [proxy-authorization] and [cookie] are admitted here and [content-type] and [user-agent] are refused (the client
    writes those once itself). A credential name carries one field: it replaces every earlier secret header of that
    name (a {!with_bearer} included). Raises nothing. *)

val with_bearer : string -> request -> request
(** [authorization: Bearer <secret>] as a secret header, replacing every earlier
    [authorization] secret header, whatever its prefix. Raises nothing. *)

val with_max_body : int -> request -> request
(** The response body cap in bytes (default {!Nl_rt_web.Wire.default_max_body}, 1 MiB). Outside 1..67108864 aborts
    (the prelude refines it). *)

val with_timeout : Nl_rt.Time.duration -> request -> request
(** The deadline over the whole exchange, DNS to the last body byte, in [Duration.t] microseconds (default 30 s).
    A duration [<= 0] makes the send [Refused (Timeout 0)] without connecting. Raises nothing. *)

val test_request_line : request -> string
(** [Https.Test.request-line]: ["GET /a/b?x=1 HTTP/1.1"]. Raises nothing. *)

val test_header_names : request -> string list
(** [Https.Test.header-names]: every header name the request would send, in send order (the client-owned [host],
    [user-agent], [accept-encoding], [connection], then [content-length] and [content-type] when sent, the plain
    headers, the secret headers); never a value. Raises nothing. *)

val request_refusal : request -> string option
(** OCaml-only test seam: the refusal {!send} would report as [Malformed w] before connecting ([Some w]), else
    [None]. Never shimmed. Raises nothing. *)

val request_bytes : request -> string
(** OCaml-only test seam: the exact request bytes {!send} would write, secret values REVEALED. Never shimmed. Raises
    nothing. *)

(** {1 Responses} *)

type response
(** A complete response: the status, the header fields (names lowercased, arrival order) and the whole body. *)

val status_of : response -> int
val header_opt : response -> string -> string option
(** The FIRST value of the header, the name compared case-insensitively. *)

val header_all : response -> string -> string list
(** Every value of the header in arrival order; [[]] when absent. *)

val body_of : response -> string

val test_response : int -> string -> response
(** [Https.Test.response]: a response with this status and body and no headers. A status outside 100..599 aborts
    (the prelude refines it into that range). *)

(** {1 Errors and sending} *)

type error =
  | Dns of string  (** the host did not resolve ([no address], or the resolver's text) *)
  | Connect of string  (** no resolved address accepted a connection *)
  | Tls of string  (** the handshake failed or the certificate was refused ([Tls.Engine.string_of_failure]) *)
  | Timeout of int  (** the configured deadline in milliseconds, rounded up; [Timeout 0] for a deadline [<= 0] *)
  | Too_large of int  (** the cap hit: 65536 for the head, 100 for the field count, the request's [max_body] for
                            the body *)
  | Malformed of string  (** the request ([path], [header]) or the response ([status], [1xx], [frame], ...) *)
  | Closed of string  (** the connection ended before the response did ([eof]), or a read or write failed *)
  | Quota_exhausted  (** the origin's quota could not pay for the send; nothing was sent *)

type conn = [ Eio.Flow.two_way_ty | Eio.Resource.close_ty ] Eio.Resource.t
(** A connected byte stream, before TLS: what a dialler returns. *)

type client
(** The Eio capabilities a send needs: a deadline (the clock), a dialler (DNS and TCP, or the in-process test pair)
    and the TLS configuration (none for {!test_client}). Holds closures; not sendable. *)

type trust
(** [Https.trust]: the decoded trust anchors, a non-empty immutable [X509.Certificate.t list]. Sendable. *)

val trust_env : Eio_unix.Stdenv.base -> (trust, string) result
(** [Https.trust-of-env]: reads the trust store ONCE through [env#fs] from the first existing file of
    [/etc/ssl/certs/ca-certificates.crt], [/etc/pki/ca-trust/extracted/pem/tls-ca-bundle.pem],
    [/etc/ssl/ca-bundle.pem] (at most 16 MiB) and decodes it with {!Nl_rt_tls.certs_of_pem}.
    [Error "trust store: ..."] when no file exists, one cannot be read, is too large or holds no anchor. No
    environment variable is read. [Eio.Cancel.Cancelled] passes through. *)

val trust_env_at : Eio.Fs.dir_ty Eio.Path.t -> string list -> (trust, string) result
(** OCaml-only test seam: {!trust_env} over these paths under this directory, in order (the first that exists).
    Never shimmed. *)

val client : _ Eio.Net.t -> [> float Eio.Time.clock_ty ] Eio.Resource.t -> trust -> client
(** [Https.client]: installs the RNG ({!Nl_rt_tls.ensure_rng}) and builds [Tls.Config.client] over
    [X509.Authenticator.chain_of_trust ~time:Ptime_clock.now] of the trust (default versions, TLS 1.2-1.3), DNS and
    TCP through the net, deadlines on the clock. A configuration the TLS library refuses aborts. *)

val client_env : Eio_unix.Stdenv.base -> (client, string) result
(** [Https.client-of-env]: {!trust_env}, then {!client} over [env#net] and [env#clock]; a configuration refusal is
    [Error "trust store: ..."] here, not an abort. *)

val install_env : Eio_unix.Stdenv.base -> (unit, string) result
(** [Https.install]: stores the trust ({!trust_env}) and [env#clock] in a process-wide cell. The first [Ok] wins:
    later calls do not read the store and only REPLACE the clock (a clock from a finished [Eio_main.run] is
    unsound). An [Error] leaves the cell empty; a later call may retry. *)

val install_anchors : Eio_unix.Stdenv.base -> X509.Certificate.t list -> unit
(** OCaml-only test seam: {!install_env} with these certificates in place of the store (the same first-wins and
    clock-replacing rules). An empty list aborts. Never shimmed. *)

val client_of_net : _ Eio.Net.t -> (client, string) result
(** [Https.client-of-net]: under the test mark ({!Nl_rt.under_test} or [NL_TEST_CHILD=1]) ONLY the test slot is
    read: the {!test_install} client, else [Error "trust store: not installed (under test: call
    Https.Test.install)"]. Unmarked, only the installed cell: {!client} over the net and the stored clock and trust,
    a fresh client per call, else [Error "trust store: not installed (call Https.install at startup)"]. *)

val installed_clock_for_test : unit -> float Eio.Time.clock_ty Eio.Resource.t option
(** OCaml-only test seam: the clock the installed cell holds now ([None] before an install). Never shimmed. *)

val test_install : (Nl_rt_web.request -> Nl_rt_web.response) -> unit
(** [Https.Test.install]: sets the test slot to {!test_client} of the handler (so it aborts unless the test mark
    holds). *)

val test_uninstall : unit -> unit
(** OCaml-only test seam: clears both the installed cell and the test slot. Never shimmed. *)

val client_of_anchors :
  ?dial:(sw:Eio.Switch.t -> string -> int -> conn) -> Eio_unix.Stdenv.base -> X509.Certificate.t list -> client
(** OCaml-only test seam: a client trusting exactly these certificates
    ([X509.Authenticator.chain_of_trust ~time:Ptime_clock.now]). [dial ~sw host port] replaces DNS and TCP (default:
    the real [getaddrinfo] and connect of [env#net]); the TLS handshake and the name check are the real ones. Never
    shimmed. A configuration the TLS library refuses aborts. *)

val test_client : (Nl_rt_web.request -> Nl_rt_web.response) -> client
(** [Https.Test.client]: every send runs in process over a fresh [Unix.socketpair], the handler answering through
    {!Nl_rt_web.serve_flow} (test mark passed) on the other end, in plain text whatever the origin (no TLS, no DNS,
    no network). The connection lives inside the send's own switch, so no switch is taken. Aborts with
    [nl: Https.Test.client: only under nl test] unless the test mark holds ({!Nl_rt.under_test} or
    [NL_TEST_CHILD=1], {!Nl_rt.Deploy.marked}). *)

val pair_client : ?marked:bool -> (Nl_rt_web.request -> Nl_rt_web.response) -> client
(** OCaml-only test seam: {!test_client} without the test-mark check, [marked] (default [false]) passed to
    {!Nl_rt_web.serve_flow} as its test mark. Never shimmed. Raises nothing. *)

val send : client -> request -> (response, error) Nl_rt.Outcome.t
(** [Https.send]. In order: the request's own refusals ([Malformed "path"], [Malformed "header"]), a deadline
    [<= 0] ([Timeout 0]), the quota ([Quota_exhausted]): each [Refused] with nothing done. Then one [Switch.run] under
    one deadline: DNS ([getaddrinfo] on the origin's port; it runs in a systhread and is not cancelled with the
    deadline), the first address that connects, the TLS handshake (SNI and the name check use the origin host), the
    write, the read. Any failure before the first request byte is written is [Refused e]; after it, [Refused e] for
    [GET] and [HEAD] and [Unknown e] for [POST]. Response caps: head 64 KiB in all (interim responses included), at
    most 100 fields per head ([Too_large 100]), at most 8 interim 1xx responses (a [101] is [Malformed "1xx"]: the
    client never asks to upgrade), body at most [max_body] (also when read to EOF);
    [HEAD], 204 and 304 have no body; a [transfer-encoding] other than exactly [chunked], or with a
    [content-length], is [Malformed]. A body with neither is read to the end of the connection, capped by
    [max_body]; under TLS that end must be the peer's close_notify, and a bare TCP FIN is [Closed "eof"], the error of
    a [content-length] body cut short. A [user_canceled] alert followed by EOF also counts as a clean end
    (tls handles that alert as a close and does not expose its type), so it reads as close_notify does. A known
    [content-length] sizes the body buffer once.
    [Eio.Cancel.Cancelled], [Nl_rt.Aborted], [Stack_overflow], [Out_of_memory], [Sys.Break], [Assert_failure] and
    [Match_failure] are re-raised, never an outcome; any other exception is [Closed "<host><path>: <slot>"], the
    exception's slot name only. *)

val send_flow : client -> request -> flow:[> Eio.Flow.two_way_ty ] Eio.Resource.t -> (response, error) Nl_rt.Outcome.t
(** OCaml-only seam: {!send} over an already connected flow (no DNS, no connect, no TLS; the flow is not closed),
    with the same checks, deadline, quota, write, read and classification; plain-text framing (a body without
    framing is read to EOF). Never shimmed. *)
