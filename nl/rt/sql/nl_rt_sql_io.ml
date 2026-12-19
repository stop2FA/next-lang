(* Third-party portions. Two parts of this file are adapted from pgx (https://github.com/arenadotio/pgx), whose
   source files carry this notice:

     PG'OCaml is a set of OCaml bindings for the PostgreSQL database.

     PG'OCaml - type safe interface to PostgreSQL.
     Copyright (C) 2005-2009 Richard Jones and other authors.

   pgx is distributed under the GNU LGPL with the OCaml linking exception: its opam file says
   "LGPL-2.0-only with OCaml-LGPL-linking-exception", its source headers "version 2 of the License, or (at your
   option) any later version". The adapted parts are [md5_reply] (the MD5 password reply of pgx's Pgx.Make) and the
   [Io] module (after the Simple_thread module of pgx_unix). Each lies between a "BEGIN portion adapted from pgx"
   comment and an "END portion adapted from pgx" comment. They were modified for nl in 2026: [md5_reply] is a
   standalone function over the connection's credentials, and [Io] reads through its own in_channel, which keeps
   the CommandComplete tag and runs the startup exchange of [startup]. These two parts remain under the pgx
   licence, whose text is in LICENSES/LGPL-2.0-with-OCaml-linking-exception.md. Everything outside them is
   under MIT. *)

(* The Io module that [Pgx.Make] expects, in direct style over Unix channels. Its in_channel keeps the
   CommandComplete tag. It performs the v3 startup and the authentication exchange itself, before pgx sees the
   socket, then replays AuthenticationOk and the buffered messages to pgx. *)

type in_channel = {
  ic : Stdlib.in_channel;
  oc : Stdlib.out_channel;
  mutable saw_c : bool;
  mutable tag : string option;
  mutable replay : string;
  mutable rpos : int;
}

let inject : (Unix.file_descr * Unix.file_descr) option ref = ref None

(* a test sets this so a connection it did not inject raises instead of opening a socket *)
let inject_only = ref false

(* tests only; read only while [inject_only] is set *)
let scram_fixed : (string * string) option ref = ref None

(* the channel each systhread last opened, keyed by thread id: concurrent connects in different systhreads never
   see each other's record *)
let opened : (int, in_channel) Hashtbl.t = Hashtbl.create 4
let opened_lock = Mutex.create ()

let take_opened () =
  let id = Thread.id (Thread.self ()) in
  Mutex.protect opened_lock (fun () ->
      let ch = Hashtbl.find_opt opened id in
      Hashtbl.remove opened id;
      ch)

(* user, database, password per systhread, the [opened] pattern with its own mutex *)
type creds = { user : string; database : string; password : string }

let creds : (int, creds) Hashtbl.t = Hashtbl.create 4
let creds_lock = Mutex.create ()

let with_credentials ~user ~database ~password f =
  let id = Thread.id (Thread.self ()) in
  Mutex.protect creds_lock (fun () -> Hashtbl.replace creds id { user; database; password });
  Fun.protect ~finally:(fun () -> Mutex.protect creds_lock (fun () -> Hashtbl.remove creds id)) f

let credentials_pending () = Mutex.protect creds_lock (fun () -> Hashtbl.length creds)

let own_creds () =
  let id = Thread.id (Thread.self ()) in
  match Mutex.protect creds_lock (fun () -> Hashtbl.find_opt creds id) with
  | Some c -> c
  | None -> failwith "Nl_rt_sql_io: no credentials for this connect"

(* The startup exchange. Every refusal is a [Failure] whose text holds no secret, raised before
   anything is written in reply, except the server-signature check (and a server-final [e=]): the server-final follows
   the client-final by protocol, so that refusal comes after the client-final was sent. An ErrorResponse is
   [Pgx.PostgreSQL_Error] with its SQLSTATE *)

let refuse m = failwith m
let max_startup_message = 1_048_576

let int32_at s pos =
  if pos + 4 > String.length s then refuse "malformed authentication request";
  Int32.to_int (String.get_int32_be s pos)

let send oc t payload =
  Option.iter (output_char oc) t;
  output_binary_int oc (String.length payload + 4);
  output_string oc payload;
  flush oc

(* one backend message: type byte, body *)
let receive ic =
  let t = Stdlib.input_char ic in
  let n = Stdlib.input_binary_int ic - 4 in
  if n < 0 || n > max_startup_message then refuse "startup message too long";
  (t, really_input_string ic n)

let error_response body =
  let rec go pos code severity message custom =
    if pos >= String.length body || body.[pos] = '\000' then { Pgx.Error_response.code; severity; message; custom = List.rev custom }
    else
      let e = match String.index_from_opt body (pos + 1) '\000' with Some e -> e | None -> String.length body in
      let v = String.sub body (pos + 1) (e - pos - 1) in
      match body.[pos] with
      | 'C' -> go (e + 1) v severity message custom
      | 'S' -> go (e + 1) code v message custom
      | 'M' -> go (e + 1) code severity v custom
      | c -> go (e + 1) code severity message ((c, v) :: custom)
  in
  raise (Pgx.PostgreSQL_Error ("Failed to authenticate with postgres server", go 0 "" "" "" []))

let cstrings body pos =
  let rec go pos acc =
    match String.index_from_opt body pos '\000' with
    | Some e when e > pos -> go (e + 1) (String.sub body pos (e - pos) :: acc)
    | _ -> List.rev acc
  in
  if pos >= String.length body then [] else go pos []

(* a NUL would end the parameter early and splice the rest in as another name and value; refused before anything is
   written, with a text that never echoes the value *)
let startup_message c =
  let params = [ ("user", c.user); ("database", c.database) ] in
  if List.exists (fun (_, v) -> String.contains v '\000') params then refuse "startup parameter holds a NUL byte; refused";
  let b = Buffer.create 64 in
  Buffer.add_int32_be b 196608l;
  List.iter (fun (k, v) -> List.iter (fun s -> Buffer.add_string b s; Buffer.add_char b '\000') [ k; v ]) params;
  Buffer.add_char b '\000';
  Buffer.contents b

(* BEGIN portion adapted from pgx *)
(* The MD5 password reply of the PostgreSQL protocol: "md5" ^ md5hex (md5hex (password ^ user) ^ salt). *)
let md5_reply c salt =
  let hex s = Digest.to_hex (Digest.string s) in
  "md5" ^ hex (hex (c.password ^ c.user) ^ salt) ^ "\000"
(* END portion adapted from pgx *)

(* SCRAM-SHA-256, RFC 5802/7677, gs2 header [n,,] (no channel binding: nl never sends SSLRequest) *)
let hmac key s = Digestif.SHA256.(to_raw_string (hmac_string ~key s))
let sha256 s = Digestif.SHA256.(to_raw_string (digest_string s))
let xor a b = String.init (String.length a) (fun i -> Char.chr (Char.code a.[i] lxor Char.code b.[i]))

let attrs s =
  List.filter_map
    (fun kv -> if String.length kv >= 2 && kv.[1] = '=' then Some (kv.[0], String.sub kv 2 (String.length kv - 2)) else None)
    (String.split_on_char ',' s)

let max_iterations = 1_000_000

let scram ic oc c =
  let user, nonce =
    match !scram_fixed with
    | Some f when !inject_only -> f
    | _ ->
        Nl_rt_tls.ensure_rng ();
        ("", Base64.encode_exn (Mirage_crypto_rng.generate 18))
  in
  let first_bare = "n=" ^ user ^ ",r=" ^ nonce in
  let first = "n,," ^ first_bare in
  let b = Buffer.create 64 in
  Buffer.add_string b "SCRAM-SHA-256\000";
  Buffer.add_int32_be b (Int32.of_int (String.length first));
  Buffer.add_string b first;
  send oc (Some 'p') (Buffer.contents b);
  let sasl_reply want =
    match receive ic with
    | 'R', body when int32_at body 0 = want -> String.sub body 4 (String.length body - 4)
    | 'E', body -> error_response body
    | _ -> refuse "scram: unexpected message during the SASL exchange"
  in
  let server_first = sasl_reply 11 in
  let a = attrs server_first in
  (* RFC 5802 5.1: a mandatory extension nl does not know ends the exchange; then r, s, i come first, in that order *)
  if List.mem_assoc 'm' a then refuse "scram: server-first message carries a mandatory extension (m=); refused";
  (match String.split_on_char ',' server_first with
   | r :: s :: i :: _ when List.for_all2 (fun f k -> String.length f >= 2 && String.sub f 0 2 = k) [ r; s; i ] [ "r="; "s="; "i=" ] -> ()
   | _ -> refuse "scram: malformed server-first message");
  let r = Option.value (List.assoc_opt 'r' a) ~default:"" in
  let n = String.length nonce in
  if not (String.length r > n && String.sub r 0 n = nonce) then refuse "scram: server nonce does not extend the client nonce";
  let salt =
    match Option.map Base64.decode (List.assoc_opt 's' a) with
    | Some (Ok s) -> s
    | _ -> refuse "scram: malformed salt"
  in
  let i =
    (* plain decimal digits only: int_of_string_opt alone would take 0x1000, 1_000 and +5 *)
    let digits v = v <> "" && String.for_all (function '0' .. '9' -> true | _ -> false) v in
    match Option.bind (List.assoc_opt 'i' a) (fun v -> if digits v then int_of_string_opt v else None) with
    | Some i when i >= 1 && i <= max_iterations -> i
    | _ -> refuse "scram: iteration count out of range"
  in
  let salted = Pbkdf.pbkdf2 ~prf:`SHA256 ~password:c.password ~salt ~count:i ~dk_len:32l in
  let client_key = hmac salted "Client Key" in
  let without_proof = "c=biws,r=" ^ r in
  let auth_message = first_bare ^ "," ^ server_first ^ "," ^ without_proof in
  let proof = xor client_key (hmac (sha256 client_key) auth_message) in
  send oc (Some 'p') (without_proof ^ ",p=" ^ Base64.encode_exn proof);
  let server_final = sasl_reply 12 in
  let expected = "v=" ^ Base64.encode_exn (hmac (hmac salted "Server Key") auth_message) in
  if not (Eqaf.equal server_final expected) then refuse "scram: server signature mismatch"

(* StartupMessage, authentication, then every message up to and including ReadyForQuery, buffered as raw bytes *)
let startup ic oc c =
  send oc None (startup_message c);
  (* [sasl_done]: after a verified SASLFinal only AuthenticationOk, an ErrorResponse or a NoticeResponse may follow *)
  let rec auth ?(sasl_done = false) () =
    match receive ic with
    | 'E', body -> error_response body
    | 'N', _ -> auth ~sasl_done ()
    | 'R', body -> (
        match int32_at body 0 with
        | 0 -> ()
        | _ when sasl_done -> refuse "scram: authentication request after the SASL exchange; refused"
        | 3 -> refuse "server asked for a cleartext password over an unencrypted connection; refused"
        | 5 ->
            if String.length body < 8 then refuse "malformed authentication request";
            send oc (Some 'p') (md5_reply c (String.sub body 4 4));
            auth ()
        | 10 ->
            let mechs = cstrings body 4 in
            if not (List.mem "SCRAM-SHA-256" mechs) then
              refuse ("scram: no supported SASL mechanism (server offers: " ^ String.concat ", " mechs ^ ")");
            scram ic oc c;
            auth ~sasl_done:true ()
        | 2 -> refuse "server asked for Kerberos V5 authentication; not supported"
        | 4 -> refuse "server asked for crypt authentication; not supported"
        | 6 -> refuse "server asked for SCM credential authentication; not supported"
        | 7 | 8 -> refuse "server asked for GSSAPI authentication; not supported"
        | 9 -> refuse "server asked for SSPI authentication; not supported"
        | n -> refuse ("unsupported authentication request " ^ string_of_int n))
    | t, _ -> refuse (Printf.sprintf "unexpected message %C during authentication" t)
  in
  auth ();
  let buf = Buffer.create 512 in
  let rec rest () =
    let t, body = receive ic in
    if t = 'E' then error_response body;
    (* the replay as a whole is capped like one message *)
    if Buffer.length buf + 5 + String.length body > max_startup_message then refuse "startup message too long";
    Buffer.add_char buf t;
    Buffer.add_int32_be buf (Int32.of_int (String.length body + 4));
    Buffer.add_string buf body;
    if t <> 'Z' then rest ()
  in
  rest ();
  (* the AuthenticationOk pgx's own loop expects first *)
  "R\000\000\000\008\000\000\000\000" ^ Buffer.contents buf

(* BEGIN portion adapted from pgx *)
module Io = struct
  type 'a t = 'a

  let return x = x
  let ( >>= ) v f = f v
  let catch f fexn = try f () with e -> fexn e

  type sockaddr = Unix of string | Inet of string * int
  type nonrec in_channel = in_channel

  (* replay: [drop] counts the writes still to swallow, pgx's StartupMessage exactly (its
     [output_binary_int] then its [output_string]; pgx 2.2 sends it with no type byte) *)
  type out_channel = { o : Stdlib.out_channel; mutable drop : int }

  let socket = function
    | Unix path -> Unix.ADDR_UNIX path
    | Inet (hostname, port) ->
        let addrs = (Unix.gethostbyname hostname).Unix.h_addr_list in
        Unix.ADDR_INET (addrs.(Random.int (Array.length addrs)), port)

  let open_connection sockaddr =
    let c = own_creds () in
    let ic, oc =
      match !inject with
      | Some (r, w) ->
          inject := None;
          (Unix.in_channel_of_descr r, Unix.out_channel_of_descr w)
      | None when !inject_only -> failwith "Nl_rt_sql_io: inject_only set and no injected connection"
      | None -> Unix.open_connection (socket sockaddr)
    in
    let ch = { ic; oc; saw_c = false; tag = None; replay = ""; rpos = 0 } in
    let id = Thread.id (Thread.self ()) in
    (* registered before the exchange, so a refused startup's socket is closed by open_session *)
    Mutex.protect opened_lock (fun () -> Hashtbl.replace opened id ch);
    ch.replay <- startup ic oc c;
    (ch, { o = oc; drop = 2 })

  type ssl_config

  let upgrade_ssl = `Not_supported
  let swallow oc = if oc.drop > 0 then (oc.drop <- oc.drop - 1; true) else false
  let output_char oc c = Stdlib.output_char oc.o c
  let output_binary_int oc n = if not (swallow oc) then Stdlib.output_binary_int oc.o n
  let output_string oc s = if not (swallow oc) then Stdlib.output_string oc.o s
  let flush oc = Stdlib.flush oc.o

  (* the replay buffer first, then the socket *)
  let next_char ch =
    if ch.rpos < String.length ch.replay then begin
      let c = ch.replay.[ch.rpos] in
      ch.rpos <- ch.rpos + 1;
      c
    end
    else Stdlib.input_char ch.ic

  (* receive_message: input_char (type byte), input_binary_int (length), one really_input (payload) *)
  let input_char ch =
    let c = next_char ch in
    ch.saw_c <- c = 'C';
    c

  let input_binary_int ch =
    if ch.rpos < String.length ch.replay then begin
      let b = Bytes.init 4 (fun _ -> next_char ch) in
      Int32.to_int (Bytes.get_int32_be b 0)
    end
    else Stdlib.input_binary_int ch.ic

  let really_input ch buf pos len =
    let k = min len (String.length ch.replay - ch.rpos) in
    if k > 0 then begin
      Bytes.blit_string ch.replay ch.rpos buf pos k;
      ch.rpos <- ch.rpos + k
    end;
    Stdlib.really_input ch.ic buf (pos + k) (len - k);
    if ch.rpos >= String.length ch.replay && ch.replay <> "" then begin
      ch.replay <- "";
      ch.rpos <- 0
    end;
    if ch.saw_c then begin
      ch.saw_c <- false;
      let n = if len > 0 && Bytes.get buf (pos + len - 1) = '\000' then len - 1 else len in
      ch.tag <- Some (Bytes.sub_string buf pos n)
    end

  let close_in ch = Stdlib.close_in ch.ic
  let getlogin () = (Unix.getpwuid (Unix.getuid ())).Unix.pw_name
  let debug = prerr_endline

  let protect f ~(finally : unit -> unit) =
    match f () with
    | x ->
        finally ();
        x
    | exception e ->
        let bt = Printexc.get_raw_backtrace () in
        finally ();
        Printexc.raise_with_backtrace e bt

  module Sequencer = struct
    type 'a monad = 'a t
    type 'a t = 'a

    let create t = t
    let enqueue t f = f t
  end
end
(* END portion adapted from pgx *)

module M = Pgx.Make (Io)
