(** TLS helpers shared by [nl_rt.tds] and the https client. No Eio; nothing here opens a
    connection or reads a file. *)

val peer_of_string : string -> ([ `Host of [ `host ] Domain_name.t | `Ip of Ipaddr.t ], string) result
(** An IP literal ([Ipaddr.of_string]) is [`Ip] (never SNI; checked against iPAddress SANs); otherwise a host name is
    [`Host]. [""], ["."] and a string that is neither are [Error "peer name ...: ..."]. Raises nothing. *)

val ensure_rng : unit -> unit
(** Installs [Mirage_crypto_rng_unix.use_default ()] when [Mirage_crypto_rng.default_generator] has none; an
    installed generator is kept. Under a [Stdlib.Mutex]: safe from several domains at once; idempotent. *)

val certs_of_pem : string -> (X509.Certificate.t list, string) result
(** The decoded certificates of a PEM bundle in bundle order; an entry that does not decode is skipped;
    [Error "trust store: no anchors"] when none decodes. Raises nothing. *)

val anchors_of_pem : string -> (X509.Authenticator.t, string) result
(** {!certs_of_pem}, then the certificates as a chain-of-trust authenticator (time [Ptime_clock.now]); an entry that does
    not decode is skipped; [Error "trust store: no anchors"] when none decodes. Raises nothing. *)
