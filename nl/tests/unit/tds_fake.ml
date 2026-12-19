(* a scripted TDS server on one end of a Unix.socketpair, run in a Thread with blocking Unix I/O;
   no TCP. Canned replies are hand-assembled token bytes (MS-TDS 2.2.7), not produced by the library under test. *)
module P = Nl_rt_tds.Tds_packet
module B = Nl_rt_tds.Tds_buf

(* the in-process certificate (shared with test_tds.ml); RNG initialised on first use *)
let test_cert =
  lazy
    (Mirage_crypto_rng_unix.use_default ();
     let key = X509.Private_key.generate ~bits:2048 `RSA in
     let dn = [ X509.Distinguished_name.(Relative_distinguished_name.singleton (CN "tds-test")) ] in
     let csr = Result.get_ok (X509.Signing_request.create dn key) in
     let t d = Option.get (Ptime.of_date (d, 1, 1)) in
     let cert = Result.get_ok (X509.Signing_request.sign csr ~valid_from:(t 2020) ~valid_until:(t 2100) key dn) in
     (cert, key))

(** {1 Canned token bytes} *)

let u8 n = String.make 1 (Char.chr n)
let w f x = let b = Buffer.create 8 in f b x; Buffer.contents b
let u16 = w B.w_u16
let u32 = w B.w_u32
let u64 = w B.w_u64
let i32 = w B.w_i32
let b_varchar = w B.w_b_varchar
let us_varchar = w B.w_us_varchar
let with_len16 body = u16 (String.length body) ^ body

(* 2.2.6.5 PRELOGIN response: option headers (token, BE offset, BE length), terminator, then the data *)
let prelogin ~encryption =
  let enc = match encryption with `Off -> 0 | `On -> 1 | `Not_sup -> 2 | `Req -> 3 in
  let opts = [ (0, "\x0F\x00\x07\xD0\x00\x00"); (1, u8 enc); (2, "\x00"); (4, "\x00") ] in
  let be16 n = u8 (n lsr 8) ^ u8 (n land 0xFF) in
  let start = (5 * List.length opts) + 1 in
  let hdrs, data, _ =
    List.fold_left
      (fun (h, d, off) (tok, v) -> (h ^ u8 tok ^ be16 off ^ be16 (String.length v), d ^ v, off + String.length v))
      ("", "", start) opts
  in
  hdrs ^ "\xFF" ^ data

(* 2.2.7.14 LOGINACK: Interface 1, TDSVersion 74000004, ProgName, ProgVersion *)
let loginack = "\xAD" ^ with_len16 ("\x01" ^ "\x74\x00\x00\x04" ^ b_varchar "fake" ^ "\x10\x00\x00\x00")

(* 2.2.7.9 ENVCHANGE: Type, NewValue, OldValue *)
let envchange ty nw old = "\xE3" ^ with_len16 (u8 ty ^ nw ^ old)
let envchange_db nw = envchange 1 (b_varchar nw) (b_varchar "master")
let envchange_packet_size n = envchange 4 (b_varchar (string_of_int n)) (b_varchar "4096")
let envchange_reset_ack = envchange 18 "\x00" "\x00"
let envchange_begin_tx d = envchange 8 ("\x08" ^ u64 d) "\x00"

(* 2.2.7.6 DONE: Status u16, CurCmd u16, DoneRowCount u64; DONE_COUNT 0x10 is set when [count] is given *)
let done_ ?(token = '\xFD') ?(status = 0) ?count () =
  let status = match count with Some _ -> status lor 0x10 | None -> status in
  String.make 1 token ^ u16 status ^ u16 0xC1 ^ u64 (Option.value count ~default:0L)

let done_more = 0x01
let done_error = 0x02
let done_attn = 0x20
let done_srverror = 0x100

(* 2.2.7.4 COLMETADATA: Count u16, per column UserType u32, Flags u16 (fNullable), TYPE_INFO, ColName *)
type col = Int_col of string | Nvarchar_col of string

let colmetadata cols =
  let one = function
    | Int_col n -> u32 0 ^ u16 1 ^ "\x26\x04" ^ b_varchar n
    | Nvarchar_col n -> u32 0 ^ u16 1 ^ "\xE7" ^ u16 100 ^ "\x09\x04\xD0\x00\x34" ^ b_varchar n
  in
  "\x81" ^ u16 (List.length cols) ^ String.concat "" (List.map one cols)

(* 2.2.7.17 ROW: TYPE_VARBYTE per column (INTN: BYTELEN; NVARCHAR: USHORTLEN, 0xFFFF NULL) *)
let int_val = function None -> "\x00" | Some n -> "\x04" ^ i32 n
let nvarchar_val = function None -> "\xFF\xFF" | Some s -> with_len16 (B.utf16le_of_utf8 s)
let row vals = "\xD1" ^ String.concat "" vals

(* 2.2.7.15 NBCROW, a NULL bitmap (bit i of byte i/8, LSB first) and only the non-NULL values;
   2.2.7.4 COLMETADATA with Count 0xFFFF, NoMetaData *)
let nbc_row vals =
  let n = List.length vals in
  let bm = Bytes.make ((n + 7) / 8) (Char.chr 0) in
  List.iteri (fun i v -> if v = None then Bytes.set_uint8 bm (i / 8) (Bytes.get_uint8 bm (i / 8) lor (1 lsl (i mod 8)))) vals;
  "\xD2" ^ Bytes.to_string bm ^ String.concat "" (List.filter_map Fun.id vals)

let no_metadata = "\x81\xFF\xFF"

(* 2.2.7.10 ERROR / 2.2.7.13 INFO: Number, State, Class, MsgText, ServerName, ProcName, LineNumber *)
let msg ?(cls = 14) tok ~number ~text =
  tok ^ with_len16 (i32 number ^ "\x01" ^ u8 cls ^ us_varchar text ^ b_varchar "fake" ^ b_varchar "" ^ i32 1)

let error ?cls ~number ~text () = msg ?cls "\xAA" ~number ~text
let info ~number ~text = msg "\xAB" ~number ~text

let login_reply ?(packet_size = 4096) () =
  loginack ^ envchange_db "nl" ^ envchange_packet_size packet_size ^ done_ ()

(** {1 The server} *)

type msg = { ptype : P.ptype; status : int; statuses : int list; sizes : int list; payload : string }
(** One received message: the first packet's type and status, every packet's Status and Length, the joined payloads. *)

type step =
  | Expect of string * (msg -> bool)  (** read one message; the label names a failed check *)
  | Reply of P.ptype * string  (** a message, split by [encode_message ~packet_size:4096] *)
  | Raw of string  (** bytes as they are (e.g. a packet without EOM) *)
  | Delay_until_attention  (** read and discard messages up to an ATTENTION (0x06) *)
  | Tls_handshake of [ `Login_only | `Full ]
      (** server handshake inside 0x12 packets; then TLS for the next message only, or for everything *)
  | Tls_handshake_inject of string
      (** a [`Full] handshake whose final flight is followed, in the same write, by these clear-text bytes (as an
          on-path attacker would append a forged reply to a genuine handshake) *)
  | Records of string * (int list -> bool)
      (** the plaintext length of every TLS application-data record read since the last [Records] (SQL Server takes
          one TDS packet per record) *)
  | Wait_eof  (** read until the client closes *)
  | Close

type io = {
  fd : Unix.file_descr;
  inbuf : Buffer.t;
  mutable pos : int;
  mutable tls : Tls.Engine.state option;
  mutable once : bool;
  chunk : int;
  tlsbuf : Buffer.t;  (* TLS bytes not yet a whole record *)
  mutable plain : int list;  (* reversed: each application-data record's plaintext length *)
}

let rec write_all fd s off =
  if off < String.length s then write_all fd s (off + Unix.write_substring fd s off (String.length s - off))

let write io bytes =
  match io.tls with
  | None -> write_all io.fd bytes 0
  | Some st -> (
      (* small records: TDS packets straddle TLS records on purpose *)
      let n = String.length bytes in
      let chunks = List.init ((n + io.chunk - 1) / io.chunk) (fun i -> String.sub bytes (i * io.chunk) (min io.chunk (n - (i * io.chunk)))) in
      match Tls.Engine.send_application_data st chunks with
      | Some (st', out) ->
          io.tls <- Some st';
          write_all io.fd out 0
      | None -> failwith "fake: TLS not established")

let rec read_exact io n =
  if Buffer.length io.inbuf - io.pos >= n then begin
    let r = Buffer.sub io.inbuf io.pos n in
    io.pos <- io.pos + n;
    r
  end
  else begin
    let b = Bytes.create 16384 in
    let k = Unix.read io.fd b 0 16384 in
    if k = 0 then raise End_of_file;
    let raw = Bytes.sub_string b 0 k in
    (match io.tls with
     | None -> Buffer.add_string io.inbuf raw
     | Some _ ->
         (* one record at a time, so each record's plaintext is seen on its own *)
         Buffer.add_string io.tlsbuf raw;
         let rec records () =
           let b = Buffer.contents io.tlsbuf in
           if String.length b >= 5 && String.length b >= 5 + String.get_uint16_be b 3 then begin
             let n = 5 + String.get_uint16_be b 3 in
             Buffer.clear io.tlsbuf;
             Buffer.add_string io.tlsbuf (String.sub b n (String.length b - n));
             (match Tls.Engine.handle_tls (Option.get io.tls) (String.sub b 0 n) with
              | Ok (st', _, `Response r, `Data d) ->
                  io.tls <- Some st';
                  Option.iter (fun r -> write_all io.fd r 0) r;
                  Option.iter (fun d -> io.plain <- String.length d :: io.plain; Buffer.add_string io.inbuf d) d
              | Error (f, `Response r) ->
                  write_all io.fd r 0;
                  failwith ("fake TLS: " ^ Tls.Engine.string_of_failure f));
             records ()
           end
         in
         records ());
    read_exact io n
  end

let read_msg io =
  let rec go first hs acc =
    let h = P.decode_header (read_exact io 8) in
    let body = read_exact io (h.length - 8) in
    let first = Option.value first ~default:h in
    let hs = h :: hs in
    if h.status land P.eom <> 0 then
      let hs = List.rev hs in
      { ptype = first.ptype; status = first.status; statuses = List.map (fun (h : P.header) -> h.status) hs;
        sizes = List.map (fun (h : P.header) -> h.length) hs; payload = String.concat "" (List.rev (body :: acc)) }
    else go (Some first) hs (body :: acc)
  in
  let m = go None [] [] in
  (* login-only encryption: the LOGIN7 message was the one encrypted message *)
  if io.once then begin
    io.once <- false;
    io.tls <- None
  end;
  m

let handshake ?(inject = "") io mode =
  let cert, key = Lazy.force test_cert in
  let cfg = Result.get_ok (Tls.Config.server ~version:(`TLS_1_2, `TLS_1_2) ~certificates:(`Single ([ cert ], key)) ()) in
  let rec loop st =
    let m = read_msg io in
    match Tls.Engine.handle_tls st m.payload with
    | Ok (st', _, `Response r, `Data _) ->
        let last = not (Tls.Engine.handshake_in_progress st') in
        Option.iter
          (fun r -> write io (String.concat "" (P.encode_message P.Prelogin ~status:0 ~packet_size:4096 r) ^ if last then inject else ""))
          r;
        if Tls.Engine.handshake_in_progress st' then loop st' else st'
    | Error (f, `Response r) ->
        write io (String.concat "" (P.encode_message P.Prelogin ~status:0 ~packet_size:4096 r));
        failwith ("fake TLS handshake: " ^ Tls.Engine.string_of_failure f)
  in
  let st = loop (Tls.Engine.server cfg) in
  io.tls <- Some st;
  io.once <- mode = `Login_only

let describe m =
  Printf.sprintf "type 0x%02X status 0x%02X packets [%s]" (P.ptype_to_int m.ptype) m.status
    (String.concat ";" (List.map string_of_int m.sizes))

let run_step io = function
  | Expect (label, ok) ->
      let m = read_msg io in
      if not (ok m) then failwith (Printf.sprintf "expect %s: %s" label (describe m));
      `Go
  | Reply (ptype, payload) ->
      write io (String.concat "" (P.encode_message ptype ~status:0 ~packet_size:4096 payload));
      `Go
  | Raw s -> (
      (* a client that stopped reading and closed (e.g. at its packet cap) makes the write fail: a normal stop *)
      match write io s with
      | () -> `Go
      | exception Unix.Unix_error ((Unix.EPIPE | Unix.ECONNRESET), _, _) -> `Stop)
  | Delay_until_attention ->
      let rec go () = if (read_msg io).ptype <> P.Attention then go () in
      go ();
      `Go
  | Tls_handshake mode ->
      handshake io mode;
      `Go
  | Tls_handshake_inject bytes ->
      handshake ~inject:bytes io `Full;
      `Go
  | Records (label, ok) ->
      let l = List.rev io.plain in
      io.plain <- [];
      if not (ok l) then failwith (Printf.sprintf "records %s: [%s]" label (String.concat ";" (List.map string_of_int l)));
      `Go
  | Wait_eof -> (
      match read_exact io 1 with
      | _ -> failwith "Wait_eof: client sent more data"
      (* a client closing with unread data resets the socket *)
      | exception (End_of_file | Unix.Unix_error (Unix.ECONNRESET, _, _)) -> `Stop)
  | Close -> `Stop

type t = { mutable thread : Thread.t option; sfd : Unix.file_descr; lock : Mutex.t; mutable closed : bool; mutable error : string option }

let serve t script chunk =
  let io = { fd = t.sfd; inbuf = Buffer.create 4096; pos = 0; tls = None; once = false; chunk; tlsbuf = Buffer.create 4096; plain = [] } in
  let rec go i = function
    | [] -> ()
    | s :: rest -> (
        match run_step io s with
        | `Go -> go (i + 1) rest
        | `Stop -> ()
        | exception e ->
            t.error <- Some (Printf.sprintf "step %d: %s" i (match e with Failure m -> m | e -> Printexc.to_string e)))
  in
  go 0 script;
  Mutex.protect t.lock (fun () ->
      t.closed <- true;
      Unix.close t.sfd)

(* a peer that closed early raises EPIPE, never SIGPIPE *)
let start ?(chunk = 37) script sfd =
  Sys.set_signal Sys.sigpipe Sys.Signal_ignore;
  (* forced here, never concurrently: the client's handshake needs the RNG this initialises *)
  ignore (Lazy.force test_cert);
  let t = { thread = None; sfd; lock = Mutex.create (); closed = false; error = None } in
  t.thread <- Some (Thread.create (fun () -> serve t script chunk) ());
  t

(* wakes a server blocked in a read: its reads return EOF *)
let stop t =
  Mutex.protect t.lock (fun () -> if not t.closed then try Unix.shutdown t.sfd Unix.SHUTDOWN_ALL with _ -> ())

let join t =
  Option.iter Thread.join t.thread;
  t.error

(* [body client_fd] owns the client end (Tds_conn.connect closes it); the server thread is joined on every path *)
let run ?chunk script body =
  let client, server = Unix.socketpair Unix.PF_UNIX Unix.SOCK_STREAM 0 in
  let t = start ?chunk script server in
  match body client with
  | v -> ( match join t with None -> v | Some e -> failwith ("fake server: " ^ e))
  | exception e -> (
      stop t;
      match join t, e with
      | Some fe, Failure m -> failwith (Printf.sprintf "%s (fake server: %s)" m fe)
      | _ -> raise e)
