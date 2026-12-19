(* TLS inside PRELOGIN over Tls.Engine; no sockets here, the connection frames records *)

type mode = Off | Login_only | Required | Strict
type trust = Ca_bundle | Fingerprint of string | Trust_any

(* 2.2.6.5: Off is ENCRYPT_NOT_SUP; Login_only is the classic client ENCRYPT_OFF (server OFF gives
   login-only encryption, ON and REQ full encryption) *)
let client_encryption = function
  | Off -> `Not_sup
  | Login_only -> `Off
  | Required -> `On
  | Strict -> invalid_arg "Tds_tls.client_encryption: strict mode is negotiated before PRELOGIN"

(* 2.2.6.5 encryption table; 3.2.5.2: a client that sent ON and gets OFF/NOT_SUP terminates. Client NOT_SUP row of
   the table: a server set to OFF or NOT_SUP answers NOT_SUP (no encryption); a server set to ON answers REQ
   and the connection is terminated. ON is never a table answer to NOT_SUP, so it is refused too. Client ENCRYPT_OFF
   row of the client-behaviour table (after the answer table): server OFF "Encrypt login packet only", ON and REQ
   "Encrypt entire connection", NOT_SUP "No encryption". nl refuses that last cell: a clear-text
   LOGIN7 under Login_only would defeat its mandatory trust, so a NOT_SUP answer is an error (use Off). *)
let negotiate mode ~server =
  match mode, server with
  | Strict, _ -> Error "strict mode is negotiated before PRELOGIN"
  | Off, (`Off | `Not_sup) -> Ok `Clear
  | Off, `Req -> Error "server requires encryption; use Required"
  | Off, `On -> Error "server answered ENCRYPT_ON to ENCRYPT_NOT_SUP (not a 2.2.6.5 table answer)"
  | Login_only, `Off -> Ok `Login_only
  | Login_only, (`On | `Req) -> Ok `Full
  | Login_only, `Not_sup -> Error "server refused encryption; use Off for a clear-text login"
  | Required, (`On | `Req) -> Ok `Full
  | Required, `Not_sup -> Error "server does not support encryption"
  | Required, `Off -> Error "server refused encryption (ENCRYPT_OFF answer to ENCRYPT_ON)"

let now () = Some (Ptime_clock.now ())

let hex_value c =
  match c with
  | '0' .. '9' -> Some (Char.code c - 48)
  | 'a' .. 'f' -> Some (Char.code c - 87)
  | 'A' .. 'F' -> Some (Char.code c - 55)
  | _ -> None

let parse_fingerprint s =
  let pre = "sha256:" in
  let lp = String.length pre in
  if String.length s <> lp + 64 || String.lowercase_ascii (String.sub s 0 lp) <> pre then
    Error (Printf.sprintf "fingerprint %S is not sha256:<64 hex digits>" s)
  else
    let hex = String.sub s lp 64 in
    let b = Bytes.create 32 in
    let rec go i =
      if i = 32 then Ok (Bytes.to_string b)
      else
        match hex_value hex.[2 * i], hex_value hex.[(2 * i) + 1] with
        | Some h, Some l -> Bytes.set b i (Char.chr ((h lsl 4) lor l)); go (i + 1)
        | _ -> Error (Printf.sprintf "fingerprint %S is not sha256:<64 hex digits>" s)
    in
    go 0

let authenticator = function
  | Trust_any -> Ok (fun ?ip:_ ~host:_ _ -> Ok None)
  | Ca_bundle -> (
      match Ca_certs.authenticator () with Ok a -> Ok a | Error (`Msg m) -> Error ("CA bundle: " ^ m))
  | Fingerprint s ->
      (* a pinned certificate: the host name is not checked (self-signed SQL Server certs name the machine) *)
      Result.map
        (fun fingerprint ?ip:_ ~host:_ certs ->
          X509.Validation.trust_cert_fingerprint ~host:None ~time:now ~hash:`SHA256 ~fingerprint certs)
        (parse_fingerprint s)

let client_config trust ~peer_name =
  let ( let* ) = Result.bind in
  let* peer = match peer_name with None -> Ok None | Some n -> Result.map Option.some (Nl_rt_tls.peer_of_string n) in
  (* checked before the trust store is read: a CA-validated certificate with no name to match is any CA's cert *)
  let* () =
    match trust, peer with
    | Ca_bundle, None -> Error "Ca_bundle trust needs a peer name (host name or IP address) to check the certificate"
    | _ -> Ok ()
  in
  let* authenticator = authenticator trust in
  let peer_name, ip = match peer with Some (`Host h) -> (Some h, None) | Some (`Ip ip) -> (None, Some ip) | None -> (None, None) in
  match Tls.Config.client ~authenticator ?peer_name ?ip ~version:(`TLS_1_2, `TLS_1_2) () with
  | Ok c -> Ok c
  | Error (`Msg m) -> Error ("TLS config: " ^ m)

(* a pinned-fingerprint mismatch names the observed leaf sha256 (a certificate fingerprint is
   public), so an operator can pin a server without Trust_any; the certificate itself (subject, names) is not
   printed *)
let failure_text = function
  | `Error (`AuthenticationFailure (`InvalidFingerprint (_, observed, _))) ->
      let hex = String.concat "" (List.init (String.length observed) (fun i -> Printf.sprintf "%02x" (Char.code observed.[i]))) in
      "authentication failure: certificate fingerprint mismatch, observed sha256:" ^ hex
  | f -> Tls.Engine.string_of_failure f

(* 3.2.5.2 Sent TLS/SSL Negotiation Packet state: each flight goes out in a 0x12 packet (framed by the caller) *)
(* the library seeds the default RNG itself when no generator is installed
   ([Nl_rt_tls.ensure_rng]: an installed generator is left alone), so a caller that never seeded gets a working TLS
   client; any exception left in [Tls.Engine.client] is an [Error] *)
let handshake ~send ~recv config =
  let rec loop st =
    match recv () with
    | "" -> Error "TLS handshake: connection closed (EOF) mid-handshake"
    | bytes -> (
        match Tls.Engine.handle_tls st bytes with
        | Ok (st', eof, `Response r, `Data d) ->
            Option.iter send r;
            if eof <> None then Error "TLS handshake: server closed the connection"
            else if Tls.Engine.handshake_in_progress st' then loop st'
            else Ok (st', Option.value d ~default:"")
        | Error (f, `Response r) ->
            send r;
            Error ("TLS handshake: " ^ failure_text f))
  in
  match
    Nl_rt_tls.ensure_rng ();
    Tls.Engine.client config
  with
  | exception e -> Error ("TLS client: " ^ Printexc.to_string e)
  | st, hello ->
      send hello;
      loop st

let wrap st s =
  match Tls.Engine.send_application_data st [ s ] with
  | Some (st', out) -> Ok (st', out)
  | None -> Error "TLS: session not established"

type input = { state : Tls.Engine.state; data : string; response : string option; closed : bool }

let unwrap st bytes =
  match Tls.Engine.handle_tls st bytes with
  | Ok (state, eof, `Response response, `Data d) ->
      Ok { state; data = Option.value d ~default:""; response; closed = eof <> None }
  | Error (f, `Response r) -> Error ("TLS: " ^ Tls.Engine.string_of_failure f, r)
