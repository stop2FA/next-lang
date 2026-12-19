(* TLS inside PRELOGIN (MS-TDS 2.2.6.5 ENCRYPTION, 3.2.5.2/3.2.5.3 client states). Sans-IO over
   Tls.Engine: the caller frames each TLS record flight in a 0x12 PRELOGIN packet during the handshake. TLS 1.2 is
   pinned. [handshake] installs Mirage_crypto_rng_unix.use_default when no default RNG generator is set; a generator
   the caller installed is kept. *)

type mode = Off | Login_only | Required | Strict
(** Client encryption choice; [Strict] (TDS 8) wraps the raw flow in TLS before any TDS byte, outside this module. *)

type trust = Ca_bundle | Fingerprint of string | Trust_any
(** Server certificate check: system CA store, a pinned "sha256:<64 hex>" certificate fingerprint, or none. *)

val client_encryption : mode -> [ `Off | `On | `Not_sup ]
(** The PRELOGIN ENCRYPTION byte this client sends: [Off] ENCRYPT_NOT_SUP, [Login_only] ENCRYPT_OFF, [Required]
    ENCRYPT_ON; [Strict] raises [Invalid_argument] (no PRELOGIN negotiation). *)

val negotiate : mode -> server:[ `Off | `On | `Not_sup | `Req ] -> ([ `Clear | `Login_only | `Full ], string) result
(** The 2.2.6.5 table. Client NOT_SUP ([Off]): server OFF/NOT_SUP [`Clear]; REQ [Error "server requires
    encryption; use Required"] (the table terminates); ON [Error] (the table never answers ON to NOT_SUP). Client OFF
    ([Login_only]), per the client-behaviour table under 2.2.6.5's answer table: server OFF [`Login_only] ("Encrypt
    login packet only"), ON/REQ [`Full] ("Encrypt entire connection"); NOT_SUP (the table's "No encryption") is
    [Error "server refused encryption; use Off for a clear-text login"]: LOGIN7 never travels in clear text under
    [Login_only]. Client ON ([Required]): ON/REQ [`Full], NOT_SUP and OFF [Error]. [Strict]: always [Error]
    (negotiated before PRELOGIN). *)

val client_config : trust -> peer_name:string option -> (Tls.Config.client, string) result
(** TLS 1.2-only client config, as a [result] because [Tls.Config.client], [Ca_certs] and
    the fingerprint/host parse can fail. A [peer_name] that parses as an IP address is never SNI; it is passed as [?ip]
    (the CA check then matches the certificate's iPAddress SAN); a host name is SNI and the dNSName check.
    [Ca_bundle] with no [peer_name] is [Error] (naming the missing peer name) before the trust store is read.
    [Fingerprint] pins the certificate and ignores the name/IP; [Trust_any] needs neither. *)

val handshake :
  send:(string -> unit) -> recv:(unit -> string) -> Tls.Config.client -> (Tls.Engine.state * string, string) result
(** Drives the client handshake: [send] each outgoing flight (every [`Response], alerts included), [recv] the next
    server bytes ("" only at EOF), until [handshake_in_progress] is false. Seeds the RNG first when unseeded (see
    the top); an exception from [Tls.Engine.client] is [Error "TLS client: ..."]. On success [Ok] carries any
    application data that arrived with the last handshake record ("" usually; the caller prepends it to its next
    read); [Error] carries the engine's [string_of_failure] (after sending the alert) or names EOF. *)

val wrap : Tls.Engine.state -> string -> (Tls.Engine.state * string, string) result
(** Encrypt application data ([send_application_data]); [Error] when the session is not established. *)

type input = { state : Tls.Engine.state; data : string; response : string option; closed : bool }
(** One [unwrap] step: plaintext ("" when none, partial records stay buffered in [state]), bytes the caller must send
    ([response]: key-update or close_notify reply), and [closed] when the peer sent close_notify (data before it is
    kept in [data]). *)

val unwrap : Tls.Engine.state -> string -> (input, string * string) result
(** Decrypt records ([handle_tls]) into an [input] that keeps the plaintext, the reply bytes and the close flag
    together, so no part of a step is dropped; [Error (msg, alert)] on a TLS failure,
    [alert] being the fatal alert the caller should send before closing. *)
