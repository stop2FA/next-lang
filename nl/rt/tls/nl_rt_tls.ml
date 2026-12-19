(* the TLS helpers nl_rt.tds and nl_rt.https share. No Eio, no sockets, no trust-store file reads *)

(* an IP literal is never SNI (RFC 6066 3); it goes to the authenticator as ?ip (iPAddress SAN check) *)
let peer_of_string n =
  (* "" and "." parse as the root domain, which names no host *)
  if n = "" || n = "." then Error (Printf.sprintf "peer name %S: not a host name or IP address" n)
  else
    match Ipaddr.of_string n with
    | Ok ip -> Ok (`Ip ip)
    | Error _ -> (
        match Result.bind (Domain_name.of_string n) Domain_name.host with
        | Ok h -> Ok (`Host h)
        | Error (`Msg m) -> Error (Printf.sprintf "peer name %S: %s" n m))

(* seed the default RNG when no generator is installed (a probe of [default_generator]; an
   installed generator is left alone). Under a mutex, since two domains may probe at once *)
let rng_lock = Mutex.create ()

let ensure_rng () =
  Mutex.protect rng_lock (fun () ->
      match Mirage_crypto_rng.default_generator () with
      | _ -> ()
      | exception Mirage_crypto_rng.No_default_generator -> Mirage_crypto_rng_unix.use_default ())

(* the decoded certificates of a PEM bundle, an entry that does not decode skipped *)
let certs_of_pem pem =
  let certs =
    X509.Certificate.fold_decode_pem_multiple
      (fun acc -> function Ok c -> c :: acc | Error _ -> acc)
      [] pem
  in
  match List.rev certs with [] -> Error "trust store: no anchors" | certs -> Ok certs

(* a PEM bundle's certificates as trust anchors ([certs_of_pem] then chain_of_trust) *)
let anchors_of_pem pem =
  Result.map (fun certs -> X509.Authenticator.chain_of_trust ~time:(fun () -> Some (Ptime_clock.now ())) certs) (certs_of_pem pem)
