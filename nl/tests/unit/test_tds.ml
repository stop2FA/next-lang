(* packet framing + primitive codecs; fixtures hand-assembled from MS-TDS 2.2.3.1 (header) and
   2.2.3.1.2 (status bits); no sockets *)
module P = Nl_rt_tds.Tds_packet
module B = Nl_rt_tds.Tds_buf

let reader s =
  let pos = ref 0 in
  fun n ->
    if !pos + n > String.length s then raise End_of_file;
    let r = String.sub s !pos n in
    pos := !pos + n;
    r

let hdr ?(status = 0) ?(spid = 0) ?(pid = 1) ptype len =
  { P.ptype; status; length = len; spid; packet_id = pid }

(* TLS-in-PRELOGIN; an in-process Tls.Engine.server, strings passed between engines, no sockets *)
module T = Nl_rt_tds.Tds_tls

(* the in-process certificate lives in Tds_fake, shared with the fake server *)
let test_cert = Tds_fake.test_cert

let hex s = String.concat "" (List.init (String.length s) (fun i -> Printf.sprintf "%02x" (Char.code s.[i])))

(* the client's [send] queues records for the server; [recv] feeds them to the server engine and returns its reply *)
type pipe = { mutable srv : Tls.Engine.state; c2s : string Queue.t; mutable srv_err : string option }

let pipe ?(version = (`TLS_1_2, `TLS_1_2)) () =
  let cert, key = Lazy.force test_cert in
  let cfg = Result.get_ok (Tls.Config.server ~version ~certificates:(`Single ([ cert ], key)) ()) in
  { srv = Tls.Engine.server cfg; c2s = Queue.create (); srv_err = None }

let feed_server p =
  let out = Buffer.create 256 and data = Buffer.create 16 in
  Queue.iter
    (fun rec_ ->
      match Tls.Engine.handle_tls p.srv rec_ with
      | Ok (st, _, `Response r, `Data d) ->
          p.srv <- st;
          Option.iter (Buffer.add_string out) r;
          Option.iter (Buffer.add_string data) d
      | Error (f, `Response r) ->
          p.srv_err <- Some (Tls.Engine.string_of_failure f);
          Buffer.add_string out r)
    p.c2s;
  Queue.clear p.c2s;
  (Buffer.contents out, Buffer.contents data)

let run_handshake ?version ?(peer = "tds-test") trust =
  let p = pipe ?version () in
  let cfg = Result.get_ok (T.client_config trust ~peer_name:(Some peer)) in
  let r = T.handshake ~send:(fun s -> Queue.add s p.c2s) ~recv:(fun () -> fst (feed_server p)) cfg in
  (p, r)

let tls_tests () =
  Run.register "tds: tls negotiation table, 16 cases (2.2.6.5)" (fun () ->
    let show = function
      | Ok `Clear -> "Clear" | Ok `Login_only -> "Login_only" | Ok `Full -> "Full" | Error e -> "Error " ^ e
    in
    let off_req = "server refused encryption (ENCRYPT_OFF answer to ENCRYPT_ON)" in
    let strict = Error "strict mode is negotiated before PRELOGIN" in
    (* client NOT_SUP row of the 2.2.6.5 table: a server set to ON answers REQ and terminates; ON is never an answer *)
    let off_req_srv = "server requires encryption; use Required" in
    (* no clear-text LOGIN7 under Login_only *)
    let login_not_sup = "server refused encryption; use Off for a clear-text login" in
    let off_on = "server answered ENCRYPT_ON to ENCRYPT_NOT_SUP (not a 2.2.6.5 table answer)" in
    List.iter
      (fun (m, server, want) -> Run.eq ~show (T.negotiate m ~server) want)
      [ (T.Off, `Off, Ok `Clear); (T.Off, `On, Error off_on); (T.Off, `Not_sup, Ok `Clear); (T.Off, `Req, Error off_req_srv);
        (* client ENCRYPT_OFF row of the client-behaviour table: OFF login only, ON/REQ entire connection *)
        (T.Login_only, `Off, Ok `Login_only); (T.Login_only, `On, Ok `Full); (T.Login_only, `Not_sup, Error login_not_sup);
        (T.Login_only, `Req, Ok `Full);
        (T.Required, `Off, Error off_req); (T.Required, `On, Ok `Full);
        (T.Required, `Not_sup, Error "server does not support encryption"); (T.Required, `Req, Ok `Full);
        (T.Strict, `Off, strict); (T.Strict, `On, strict); (T.Strict, `Not_sup, strict); (T.Strict, `Req, strict) ];
    Run.eq (T.client_encryption T.Off) `Not_sup;
    Run.eq (T.client_encryption T.Login_only) `Off;
    Run.eq (T.client_encryption T.Required) `On;
    Run.fails (fun () -> T.client_encryption T.Strict));
  Run.register "tds: tls handshake against Tls.Engine.server, Trust_any, wrap/unwrap both ways" (fun () ->
    let p, r = run_handshake T.Trust_any in
    let st, early = match r with Ok x -> x | Error e -> failwith e in
    Run.eq early "";
    Run.eq (Tls.Engine.handshake_in_progress p.srv) false;
    (match Tls.Engine.epoch st with
     | Ok e -> Run.eq (e.Tls.Core.protocol_version = `TLS_1_2) true
     | Error () -> failwith "no epoch");
    (* a host name is SNI *)
    (match Tls.Engine.epoch p.srv with
     | Ok e -> Run.eq (Option.map Domain_name.to_string e.Tls.Core.own_name) (Some "tds-test")
     | Error () -> failwith "no server epoch");
    let st, rec_ = Result.get_ok (T.wrap st "LOGIN7 bytes") in
    Run.eq (rec_ <> "LOGIN7 bytes") true;
    Queue.add rec_ p.c2s;
    let _, got = feed_server p in
    Run.eq ~show:String.escaped got "LOGIN7 bytes";
    let srv, out = Option.get (Tls.Engine.send_application_data p.srv [ "reply tokens" ]) in
    p.srv <- srv;
    let i = Result.get_ok (T.unwrap st out) in
    Run.eq ~show:String.escaped i.T.data "reply tokens";
    Run.eq i.T.response None;
    Run.eq i.T.closed false;
    (* a second message keeps the record sequence in step *)
    let _, rec2 = Result.get_ok (T.wrap i.T.state "second") in
    Queue.add rec2 p.c2s;
    Run.eq (snd (feed_server p)) "second");
  Run.register "tds: tls unwrap of a record split across two reads yields the full plaintext" (fun () ->
    let p, r = run_handshake T.Trust_any in
    let st, _ = Result.get_ok r in
    let srv, out = Option.get (Tls.Engine.send_application_data p.srv [ "split across two reads" ]) in
    p.srv <- srv;
    let h = String.length out / 2 in
    let a = Result.get_ok (T.unwrap st (String.sub out 0 h)) in
    Run.eq a.T.data "";
    let b = Result.get_ok (T.unwrap a.T.state (String.sub out h (String.length out - h))) in
    Run.eq ~show:String.escaped b.T.data "split across two reads");
  Run.register "tds: tls unwrap keeps data before close_notify; a failure carries its alert" (fun () ->
    let p, r = run_handshake T.Trust_any in
    let st, _ = Result.get_ok r in
    let srv, out = Option.get (Tls.Engine.send_application_data p.srv [ "last words" ]) in
    let _, bye = Tls.Engine.send_close_notify srv in
    let i = Result.get_ok (T.unwrap st (out ^ bye)) in
    Run.eq ~show:String.escaped i.T.data "last words";
    Run.eq i.T.closed true;
    (* tls 2.0.3 answers a received close_notify with nothing; the reply slot is still threaded through *)
    Run.eq i.T.response None;
    (* garbage after the session is a TLS failure carrying the alert to send *)
    match T.unwrap st "\x17\x03\x03\x00\x05hello" with
    | Ok _ -> failwith "garbage record accepted"
    | Error (m, alert) -> Run.contains m "TLS: "; Run.eq (alert <> "") true);
  Run.register "tds: tls handshake fails on EOF (recv returns \"\") instead of looping" (fun () ->
    let p = pipe () in
    let cfg = Result.get_ok (T.client_config T.Trust_any ~peer_name:None) in
    let calls = ref 0 in
    let recv () = incr calls; if !calls = 1 then fst (feed_server p) else "" in
    (match T.handshake ~send:(fun s -> Queue.add s p.c2s) ~recv cfg with
     | Ok _ -> failwith "handshake should fail"
     | Error e -> Run.contains e "EOF");
    Run.eq !calls 2);
  Run.register "tds: tls Ca_bundle without a peer name is rejected before the trust store is read" (fun () ->
    match T.client_config T.Ca_bundle ~peer_name:None with
    | Ok _ -> failwith "Ca_bundle with no peer name accepted"
    | Error e -> Run.contains e "needs a peer name"; Run.eq (String.starts_with ~prefix:"CA bundle" e) false);
  Run.register "tds: tls IP peer is not SNI; Fingerprint succeeds by IP, Ca_bundle by IP checks the IP" (fun () ->
    let cert, _ = Lazy.force test_cert in
    let fp = "sha256:" ^ hex (X509.Certificate.fingerprint `SHA256 cert) in
    List.iter
      (fun peer ->
        let p, r = run_handshake ~peer (T.Fingerprint fp) in
        (match r with Ok _ -> () | Error e -> failwith e);
        match Tls.Engine.epoch p.srv with
        | Ok e -> Run.eq e.Tls.Core.own_name None
        | Error () -> failwith "no server epoch")
      [ "10.1.2.3"; "::1" ];
    (* Ca_bundle with an IP is not the no-peer-name error; it may only fail on the host trust store itself *)
    match T.client_config T.Ca_bundle ~peer_name:(Some "10.1.2.3") with
    | Ok _ -> ()
    | Error e -> Run.contains e "CA bundle: ");
  Run.register "tds: tls wrong Fingerprint fails the handshake, server gets the alert" (fun () ->
    let p, r = run_handshake (T.Fingerprint ("sha256:" ^ String.make 64 '0')) in
    (match r with
     | Ok _ -> failwith "handshake should fail"
     | Error e -> Run.contains e "TLS handshake: "; Run.contains e "authentication failure");
    (* the client's alert reaches the server engine *)
    Run.eq (Queue.is_empty p.c2s) false;
    ignore (feed_server p);
    Run.eq (p.srv_err <> None) true);
  Run.register "tds: tls wrong Fingerprint names the observed leaf sha256, not the certificate" (fun () ->
    let cert, _ = Lazy.force test_cert in
    let fp = "sha256:" ^ hex (X509.Certificate.fingerprint `SHA256 cert) in
    match run_handshake (T.Fingerprint ("sha256:" ^ String.make 64 'a')) with
    | _, Ok _ -> failwith "handshake should fail"
    | _, Error e ->
        Run.eq e ("TLS handshake: authentication failure: certificate fingerprint mismatch, observed " ^ fp));
  Run.register "tds: tls right Fingerprint succeeds; malformed fingerprint rejected" (fun () ->
    let cert, _ = Lazy.force test_cert in
    let fp = "sha256:" ^ hex (X509.Certificate.fingerprint `SHA256 cert) in
    (match run_handshake (T.Fingerprint fp) with _, Ok _ -> () | _, Error e -> failwith e);
    (match run_handshake (T.Fingerprint (String.uppercase_ascii fp)) with _, Ok _ -> () | _, Error e -> failwith e);
    Run.eq (Result.is_error (T.client_config (T.Fingerprint "sha256:abc") ~peer_name:None)) true;
    Run.eq (Result.is_error (T.client_config (T.Fingerprint ("md5:" ^ String.make 64 'a')) ~peer_name:None)) true);
  Run.register "tds: tls peer name \"\" or \".\" is refused" (fun () ->
    List.iter
      (fun n ->
        match T.client_config T.Trust_any ~peer_name:(Some n) with
        | Ok _ -> failwith (Printf.sprintf "peer name %S accepted" n)
        | Error e -> Run.contains e "peer name")
      [ ""; "." ]);
  Run.register "tds: tls pinned to 1.2, a 1.3-only server fails the handshake" (fun () ->
    let p, r = run_handshake ~version:(`TLS_1_3, `TLS_1_3) T.Trust_any in
    (match r with Ok _ -> failwith "handshake should fail" | Error e -> Run.contains e "TLS handshake: ");
    match p.srv_err with Some e -> Run.contains e "no configured version: TLS 1.2" | None -> failwith "server accepted")

let init () =
  tls_tests ();
  Run.register "tds: header round trip, Length and SPID big-endian" (fun () ->
    (* 2.2.3.1: Type, Status, Length(BE), SPID(BE), PacketID, Window *)
    let h = hdr ~status:1 ~spid:0x0102 ~pid:7 P.Login7 0x1234 in
    let w = P.encode_header h in
    Run.eq ~show:String.escaped w "\x10\x01\x12\x34\x01\x02\x07\x00";
    Run.eq (P.decode_header w) h;
    Run.eq P.eom 1;
    Run.eq P.reset_bit 8);
  Run.register "tds: 20 KB at packet size 4096 splits into 6 packets, ids 1..6, EOM last only" (fun () ->
    let payload = String.init 20480 (fun i -> Char.chr (i land 0xFF)) in
    let ps = P.encode_message P.Sql_batch ~status:0 ~packet_size:4096 payload in
    Run.eq (List.length ps) 6;
    List.iteri (fun i p ->
        let h = P.decode_header (String.sub p 0 8) in
        Run.eq h.packet_id (i + 1);
        Run.eq h.length (String.length p);
        Run.eq (h.status land P.eom <> 0) (i = 5)) ps;
    Run.eq (String.length (List.nth ps 5)) 48;
    let h, body = P.read_message (reader (String.concat "" ps)) in
    Run.eq h.packet_id 1;
    Run.eq (body = payload) true);
  Run.register "tds: packet ids wrap modulo 256" (fun () ->
    let ps = P.encode_message P.Rpc ~status:P.reset_bit ~packet_size:9 (String.make 300 'x') in
    Run.eq (List.length ps) 300;
    let id i = (P.decode_header (String.sub (List.nth ps i) 0 8)).packet_id in
    Run.eq (id 254, id 255, id 256, id 299) (255, 0, 1, 44);
    Run.eq ((P.decode_header (String.sub (List.hd ps) 0 8)).status) P.reset_bit);
  Run.register "tds: empty payload is one 8-byte EOM packet" (fun () ->
    match P.encode_message P.Prelogin ~status:0 ~packet_size:4096 "" with
    | [ p ] ->
        Run.eq ~show:String.escaped p "\x12\x01\x00\x08\x00\x00\x01\x00";
        let h, body = P.read_message (reader p) in
        Run.eq (h.ptype, body) (P.Prelogin, "")
    | _ -> failwith "expected one packet");
  Run.register "tds: header Length < 8 is an error naming the length" (fun () ->
    match P.read_message (reader "\x04\x01\x00\x05\x00\x00\x01\x00") with
    | exception Failure m -> Run.contains m "length 5 < 8"
    | _ -> failwith "expected Failure");
  Run.register "tds: short read propagates End_of_file" (fun () ->
    let p = List.hd (P.encode_message P.Reply ~status:0 ~packet_size:4096 "hello") in
    match P.read_message (reader (String.sub p 0 10)) with
    | exception End_of_file -> ()
    | _ -> failwith "expected End_of_file");
  Run.register "tds: utf-16le round trip incl. non-BMP" (fun () ->
    let s = "aé€😀z" in
    let u = B.utf16le_of_utf8 s in
    Run.eq ~show:String.escaped u "a\x00\xe9\x00\xac\x20\x3d\xd8\x00\xdez\x00";
    Run.eq (B.utf8_of_utf16le u) s;
    Run.eq (B.utf16_length s) 6;
    Run.fails (fun () -> B.utf8_of_utf16le "\x3d\xd8z\x00");
    Run.fails (fun () -> B.utf8_of_utf16le "\x00\xde"));
  Run.register "tds: b_varchar with 255 chars, us_varchar, b_varbyte" (fun () ->
    let b = Buffer.create 16 in
    let s = String.make 255 'q' in
    B.w_b_varchar b s;
    Run.eq (Buffer.length b) (1 + 510);
    Run.eq (Buffer.nth b 0) '\255';
    Run.eq (B.r_b_varchar (B.cursor (Buffer.contents b))) s;
    Run.fails (fun () -> B.w_b_varchar (Buffer.create 1) (String.make 256 'q'));
    let b = Buffer.create 16 in
    B.w_us_varchar b "h😀";
    B.w_b_varbyte b "\x01\x02";
    let c = B.cursor (Buffer.contents b) in
    Run.eq (B.r_us_varchar c) "h😀";
    Run.eq (B.r_b_varbyte c) "\x01\x02";
    Run.eq (B.remaining c) 0);
  Run.register "tds: integer primitives little-endian" (fun () ->
    let b = Buffer.create 32 in
    B.w_u8 b 0xAB; B.w_u16 b 0x0102; B.w_u32 b 0xFFFF_FFFE; B.w_i32 b (-2);
    B.w_u64 b 0x0102030405060708L; B.w_i64 b (-1L);
    let s = Buffer.contents b in
    Run.eq ~show:String.escaped (String.sub s 0 7) "\xab\x02\x01\xfe\xff\xff\xff";
    let c = B.cursor s in
    Run.eq (B.r_u8 c) 0xAB; Run.eq (B.r_u16 c) 0x0102; Run.eq (B.r_u32 c) 0xFFFF_FFFE; Run.eq (B.r_i32 c) (-2);
    Run.eq (B.r_u64 c) 0x0102030405060708L; Run.eq (B.r_i64 c) (-1L);
    Run.fails (fun () -> B.r_u8 c);
    Run.fails (fun () -> B.w_u16 (Buffer.create 1) 65536));
  Run.register "tds: property read (encode x) = x" (fun () ->
    let st = Random.State.make [| 42 |] in
    let g = QCheck2.Gen.(pair (int_range 0 40000) (int_range 512 4096)) in
    for _ = 1 to 50 do
      let n, ps = QCheck2.Gen.generate1 ~rand:st g in
      let x = String.init n (fun _ -> Char.chr (Random.State.int st 256)) in
      let wire = String.concat "" (P.encode_message P.Reply ~status:0 ~packet_size:ps x) in
      let _, y = P.read_message (reader wire) in
      if x <> y then failwith (Printf.sprintf "mismatch n=%d ps=%d" n ps)
    done)

(* PRELOGIN / LOGIN7 *)
module PL = Nl_rt_tds.Tds_prelogin
module L7 = Nl_rt_tds.Tds_login7

let unhex s =
  let s = String.concat "" (String.split_on_char ' ' s) in
  String.init (String.length s / 2) (fun i -> Char.chr (int_of_string ("0x" ^ String.sub s (2 * i) 2)))

(* The ex41 to ex49 byte strings are the example packets of the Microsoft MS-TDS open specification (chapter 4, the sections cited in nl/rt/tds/README.md). *)
(* MS-TDS 4.1 Pre-Login request, payload after the 8-byte packet header *)
let ex41 = unhex "00001A0006 0100200001 0200210001 0300220004 0400260001 FF 090000000000 01 00 B80D0000 01"
(* MS-TDS 4.2 Login request, payload after the packet header (0x88 bytes) *)
let ex42 =
  unhex
    "88000000 02000972 00100000 00000007 00010000 00000000 E0030000 00000000 09040000 5E000800 6E000200 72000000 \
     72000700 80000000 80000000 80000400 88000000 88000000 00508BE2 B78F8800 00008800 00008800 00000000 0000 \
     73006B00 6F007300 74006F00 76003100 73006100 4F005300 51004C00 2D003300 32004F00 44004200 4300"

let u16 s i = Char.code s.[i] lor (Char.code s.[i + 1] lsl 8)
let u32 s i = u16 s i lor (u16 s (i + 2) lsl 16)

let l7 ?(ro = false) () =
  { L7.hostname = "skostov1"; username = "sa"; password = "pw\xc3\xa9"; appname = "OSQL-32"; servername = "";
    database = ""; packet_size = 4096; read_only_intent = ro; client_lcid = 0x0409 }

let init () =
  init ();
  Run.register "tds: prelogin encode matches 4.1 example" (fun () ->
    (* version (9,0): payload byte-exact with the example except THREADID (a real id there, zero here) *)
    let e = PL.encode ~encryption:`On ~version:(9, 0) in
    Run.eq (String.length e) 39;
    (* example THREADID bytes B8 0D 00 00 are a real thread id; ours are zero: compare all else *)
    Run.eq ~show:String.escaped (String.sub e 0 34) (String.sub ex41 0 34);
    Run.eq e.[38] (Char.chr 0); (* MARS: example asks 1, we send 0 *)
    Run.eq (String.sub e 34 4) "\x00\x00\x00\x00";
    Run.eq ~show:String.escaped (String.sub e 0 26) (String.sub ex41 0 26));
  Run.register "tds: prelogin decode example and server reply with ENCRYPTION 0x02" (fun () ->
    (match PL.decode ex41 with
     | Ok r -> Run.eq r.PL.version (9, 0); Run.eq r.PL.encryption `On; Run.eq r.PL.mars true; Run.eq r.PL.instance_ok true
     | Error m -> failwith m);
    (* hand-built per 2.2.6.5: unknown token 0x20 (2 bytes) skipped; VERSION 11.0, ENCRYPTION 0x02 *)
    let reply = "\x20\x00\x10\x00\x02" ^ "\x00\x00\x12\x00\x06" ^ "\x01\x00\x18\x00\x01" ^ "\xFF"
                ^ "\xAA\xBB" ^ "\x0b\x00\x00\x00\x00\x00" ^ "\x02" in
    (match PL.decode reply with
     | Ok r -> Run.eq r.PL.version (11, 0); Run.eq r.PL.encryption `Not_sup; Run.eq r.PL.mars false
     | Error m -> failwith m));
  Run.register "tds: prelogin decode errors" (fun () ->
    let is_err = function Error _ -> true | Ok _ -> false in
    Run.eq (is_err (PL.decode "\x01\x00\x06\x00\x01\xFF\x00")) false;
    Run.eq (is_err (PL.decode "\x01\x00\x09\x00\x01\xFF\x00")) true; (* offset+length past the end *)
    Run.eq (is_err (PL.decode "\x01\x00\x06\x00\x01\x00")) true;     (* no terminator *)
    Run.eq (is_err (PL.decode "\x00\x00\x06\x00\x01\xFF\x00")) true; (* no ENCRYPTION *)
    Run.eq (is_err (PL.decode "\x01\x00\x02\x00\x01\xFF\x00")) true; (* offset 2 inside the table *)
    Run.eq (is_err (PL.decode "")) true);
  Run.register "tds: login7 encode matches 4.2 example offsets" (fun () ->
    let e = L7.encode { (l7 ()) with password = "" } in
    (* 4.2 is a 7.2 login with no extension and CltIntName "ODBC": compared byte-exact are the fixed header
       fields that agree (Length/TDSVersion/OptionFlags3/Unused slot differ by design), the
       host/user/password/app offset+length pairs, and the host/user/app data *)
    Run.eq (String.sub e 8 8) (String.sub ex42 8 8) ~show:String.escaped;      (* PacketSize, ClientProgVer *)
    Run.eq (String.sub e 20 4) (String.sub ex42 20 4) ~show:String.escaped;    (* ConnectionID; ClientPID differs *)
    Run.eq e.[24] ex42.[24];                                                   (* OptionFlags1 0xE0 *)
    Run.eq (String.sub e 28 8) (String.sub ex42 28 8) ~show:String.escaped;    (* TimeZone, LCID *)
    Run.eq (String.sub e 36 20) (String.sub ex42 36 20) ~show:String.escaped;  (* host,user,pass,app,server *)
    Run.eq (String.sub e 94 34) (String.sub ex42 94 34) ~show:String.escaped;  (* host+user+app data (no pw) *)
    Run.eq (u32 e 0) (String.length e);
    Run.eq (String.sub e 4 4) "\x04\x00\x00\x74";
    Run.eq (Char.code e.[25]) 0x03; Run.eq (Char.code e.[27]) 0x18;
    Run.eq (String.sub e 24 4 = "\xE0\x03\x00\x18") true;
    Run.eq (String.sub e 72 6) "\x00\x00\x00\x00\x00\x00"); (* ClientID: ours zero, example has a MAC *)
  Run.register "tds: login7 scrambled password per 2.2.6.4" (fun () ->
    (* 'a' = 0x61 -> swap nibbles 0x16 -> xor 0xA5 = 0xB3; 0x00 -> 0xA5 *)
    Run.eq ~show:String.escaped (L7.scramble "a\x00") "\xb3\xa5";
    let e = L7.encode (l7 ()) in
    let off = u16 e 44 and n = u16 e 46 in
    Run.eq n 3;
    Run.eq ~show:String.escaped (String.sub e off 6) (L7.scramble (B.utf16le_of_utf8 "pw\xc3\xa9")));
  Run.register "tds: login7 every offset/length pair points inside the message" (fun () ->
    List.iter (fun ro ->
      let e = L7.encode (l7 ~ro ()) in
      let n = String.length e in
      Run.eq (u32 e 0) n;
      (* pairs: 9 at 36, 3 at 78 (SSPI, AtchDB, ChangePwd); unit size 2 bytes except the 4-byte extension slot *)
      let chk i unit =
        let o = u16 e i and c = u16 e (i + 2) in
        if o < 94 || o + (c * unit) > n then failwith (Printf.sprintf "pair at %d: %d+%d*%d > %d" i o c unit n)
      in
      for k = 0 to 8 do chk (36 + (4 * k)) (if k = 5 then 1 else 2) done;
      for k = 0 to 2 do chk (78 + (4 * k)) 2 done;
      (* extension DWORD points at FeatureExt: UTF8_SUPPORT 0x0A, len 1, data 1, terminator 0xFF *)
      let ext = u32 e (u16 e 56) in
      Run.eq ~show:String.escaped (String.sub e ext (n - ext)) "\x0A\x01\x00\x00\x00\x01\xFF";
      Run.eq e.[n - 1] '\xFF';
      Run.eq (Char.code e.[26]) (if ro then 0x20 else 0)) [ false; true ];
    (* language and client name *)
    let e = L7.encode (l7 ()) in
    let s i = B.utf8_of_utf16le (String.sub e (u16 e i) (2 * u16 e (i + 2))) in
    Run.eq (s 60) "nl_rt.tds"; Run.eq (s 64) "us_english"; Run.eq (s 36) "skostov1");
  Run.register "tds: utf16 non-BMP B_VARCHAR counts code units" (fun () ->
    let s = String.concat "" (List.init 128 (fun _ -> "\xF0\x9F\x98\x80")) in
    Run.eq (B.utf16_length s) 256;
    Run.fails (fun () -> B.w_b_varchar (Buffer.create 16) s);
    let b = Buffer.create 600 in
    B.w_us_varchar b s;
    Run.eq (String.sub (Buffer.contents b) 0 2) "\x00\x01";
    Run.eq (Buffer.length b) 514)

(* SQLBatch / RPC / TYPE_INFO; fixtures from MS-TDS 4.6, 4.8 and the 2.2.5.4 / 2.2.5.5.1 rules *)
module Ty = Nl_rt_tds.Tds_types
module Bt = Nl_rt_tds.Tds_batch
module Rpc = Nl_rt_tds.Tds_rpc

(* 4.6 SQL Batch Client Request, payload after the 8-byte packet header; its TransactionDescriptor bytes are
   00..00 01 (LE u64 0x0100000000000000) and OutstandingRequestCount 0 *)
let ex46 =
  unhex
    "16000000 12000000 0200 0000000000000001 00000000 \
     0A00 73006500 6C006500 63007400 20002700 66006F00 6F002700 20006100 73002000 27006200 61007200 27000A00 \
     20002000 20002000 20002000 20002000"

(* 4.8 RPC Client Request, payload after the packet header: proc name "foo3", one unnamed INTN(2) NULL parameter
   with fDefaultValue *)
let ex48 =
  unhex
    "16000000 12000000 0200 0000000000000001 00000000 0400 66006F00 6F003300 0000 00 02 2602 00"

let ex_tx = 0x0100000000000000L
let ti t = let b = Buffer.create 16 in Ty.write_type_info t b; Buffer.contents b
let tv t v = let b = Buffer.create 16 in Ty.write_value t v b; Buffer.contents b

(* TYPE_INFO, then the NULL value, then one value, as hex *)
let tnv t v = hex (ti t) ^ " " ^ hex (tv t Ty.Null) ^ " " ^ hex (tv t v)

let all_types : Ty.sqltype list =
  [ Bit; Int `I1; Int `I2; Int `I4; Int `I8; Float `F4; Float `F8; Decimal (1, 0); Decimal (9, 2); Decimal (19, 4);
    Decimal (28, 10); Decimal (38, 38); Nvarchar (Some 1); Nvarchar (Some 4000); Nvarchar None; Varchar (Some 8000);
    Varchar None; Guid; Date; Datetime2 0; Datetime2 3; Datetime2 7; Datetimeoffset 0; Datetimeoffset 4;
    Datetimeoffset 7; Varbinary (Some 16); Varbinary None ]

(* a small local reader for the DECIMALN value: length, sign (1 = nonnegative), LE magnitude (2.2.5.5.1.6) *)
let read_decimal s =
  let len = Char.code s.[0] in
  let mag = ref Z.zero in
  for i = len downto 2 do mag := Z.add (Z.shift_left !mag 8) (Z.of_int (Char.code s.[i])) done;
  (Char.code s.[1] = 0, Z.to_string !mag, len)

let init () =
  init ();
  Run.register "tds: batch encode matches the 4.6 example payload" (fun () ->
    let text = "\nselect 'foo' as 'bar'\n        " in
    Run.eq ~show:hex (Bt.encode ~outstanding:0 ~tx:ex_tx text) ex46;
    (* the default OutstandingRequestCount is 1 (2.2.5.3.2, autocommit); only bytes 18..21 differ *)
    let d = Bt.encode ~tx:ex_tx text in
    Run.eq ~show:hex (String.sub d 18 4) "\x01\x00\x00\x00";
    Run.eq ~show:hex (String.sub d 0 18 ^ String.sub d 22 (String.length d - 22))
      (String.sub ex46 0 18 ^ String.sub ex46 22 (String.length ex46 - 22));
    Run.eq ~show:hex (Bt.all_headers 0L) (unhex "16000000 12000000 0200 0000000000000000 01000000"));
  Run.register "tds: rpc encode matches the 4.8 example payload (named proc, INTN NULL fDefaultValue)" (fun () ->
    let p = { Rpc.name = ""; status = 0x02; ty = Ty.Int `I2; v = Ty.Null } in
    Run.eq ~show:(function Ok s -> hex s | Error e -> e)
      (Rpc.encode ~outstanding:0 ~tx:ex_tx (Rpc.Proc_name "foo3") [ p ]) (Ok ex48);
    Run.eq ~show:(function Ok s -> hex s | Error e -> e) (Rpc.encode_param p) (Ok (unhex "00 02 2602 00")));
  Run.register "tds: rpc sp_executesql byte layout (ProcID 10, @stmt, @params, @p1)" (fun () ->
    let le32 n = hex (String.init 4 (fun i -> Char.chr ((n lsr (8 * i)) land 0xff))) in
    let plp s = "feffffffffffffff" ^ (if s = "" then "" else le32 (String.length s) ^ hex s) ^ "00000000" in
    let nv = "e7ffff0904d00034" in
    let u = B.utf16le_of_utf8 in
    let hdr = hex (Bt.all_headers 0L) ^ "ffff0a00" ^ "0000" in
    let got = Rpc.encode_execute_sql ~tx:0L ~stmt:"select @p1" ~params:[ ("@p1", Ty.Int `I4, Ty.Int 5L) ] in
    let want =
      hdr ^ "0000" ^ nv ^ plp (u "select @p1") ^ "0000" ^ nv ^ plp (u "@p1 int")
      ^ "03" ^ hex (u "@p1") ^ "00" ^ "2604" ^ "0405000000"
    in
    let show = function Ok s -> s | Error e -> "Error " ^ e in
    Run.eq ~show (Result.map hex got) (Ok want);
    (* no parameters: @stmt only *)
    Run.eq ~show
      (Result.map hex (Rpc.encode_execute_sql ~tx:0L ~stmt:"select 1" ~params:[]))
      (Ok (hdr ^ "0000" ^ nv ^ plp (u "select 1"))));
  Run.register "tds: rpc Unsupported, mismatch and out-of-range values are Error" (fun () ->
    let err r = match r with Error _ -> () | Ok _ -> failwith "expected Error" in
    err (Rpc.encode_execute_sql ~tx:0L ~stmt:"s" ~params:[ ("@p1", Ty.Unsupported "xml", Ty.Text "<a/>") ]);
    err (Rpc.encode_execute_sql ~tx:0L ~stmt:"s" ~params:[ ("@p1", Ty.Int `I4, Ty.Text "1") ]);
    err (Rpc.encode_execute_sql ~tx:0L ~stmt:"s" ~params:[ ("@p1", Ty.Int `I1, Ty.Int 256L) ]);
    err (Rpc.encode_execute_sql ~tx:0L ~stmt:"s" ~params:[ ("@p1", Ty.Int `I4, Ty.Int 2147483648L) ]);
    err (Rpc.encode_execute_sql ~tx:0L ~stmt:"s"
      ~params:[ ("@p1", Ty.Decimal (5, 2), Ty.Decimal { negative = false; digits = "123456"; scale = 2 }) ]);
    err (Rpc.encode_execute_sql ~tx:0L ~stmt:"s"
      ~params:[ ("@p1", Ty.Decimal (19, 2), Ty.Decimal { negative = false; digits = "1"; scale = 3 }) ]);
    err (Rpc.encode_execute_sql ~tx:0L ~stmt:"s" ~params:[ ("@p1", Ty.Nvarchar (Some 2), Ty.Text "abc") ]);
    err (Rpc.encode_execute_sql ~tx:0L ~stmt:"s" ~params:[ ("@p1", Ty.Nvarchar (Some 4001), Ty.Null) ]);
    err (Rpc.encode_execute_sql ~tx:0L ~stmt:"s" ~params:[ ("@p1", Ty.Guid, Ty.Guid "short") ]);
    err (Rpc.encode_execute_sql ~tx:0L ~stmt:"s"
      ~params:
        [ ("@p1", Ty.Datetimeoffset 0, Ty.Datetimeoffset { days = 0; ticks = 0L; scale = 0; offset_min = 841 }) ]);
    err (Rpc.encode_execute_sql ~tx:0L ~stmt:"s"
      ~params:[ ("@p1", Ty.Datetime2 0, Ty.Datetime2 { days = 0; ticks = 86400L; scale = 0 }) ]);
    Run.fails (fun () -> ti (Ty.Unsupported "xml"));
    Run.fails (fun () -> Ty.declaration (Ty.Unsupported "xml")));
  Run.register "tds: typeinfo @params declaration text" (fun () ->
    Run.eq ~show:Fun.id
      (Ty.params_declaration [ ("@p1", Ty.Int `I4); ("@p2", Ty.Nvarchar None); ("@p3", Ty.Decimal (19, 4)) ])
      "@p1 int,@p2 nvarchar(max),@p3 decimal(19,4)";
    Run.eq ~show:Fun.id (String.concat " " (List.map Ty.declaration all_types))
      "bit tinyint smallint int bigint real float decimal(1,0) decimal(9,2) decimal(19,4) decimal(28,10) \
       decimal(38,38) nvarchar(1) nvarchar(4000) nvarchar(max) varchar(8000) varchar(max) uniqueidentifier date \
       datetime2(0) datetime2(3) datetime2(7) datetimeoffset(0) datetimeoffset(4) datetimeoffset(7) varbinary(16) \
       varbinary(max)");
  (* TYPE_INFO (2.2.5.6), NULL, one value; type bytes 2.2.5.4.3, value layouts 2.2.5.5.1 *)
  Run.register "tds: typeinfo bit/int/float writers (BITN 0x68, INTN 0x26, FLTN 0x6D; 2.2.5.4.3)" (fun () ->
    Run.eq ~show:Fun.id (tnv Bit (Bool true)) "6801 00 0101";
    Run.eq ~show:Fun.id (tnv (Int `I1) (Int 255L)) "2601 00 01ff";
    Run.eq ~show:Fun.id (tnv (Int `I2) (Int (-2L))) "2602 00 02feff";
    Run.eq ~show:Fun.id (tnv (Int `I4) (Int 1L)) "2604 00 0401000000";
    Run.eq ~show:Fun.id (tnv (Int `I8) (Int (-1L))) "2608 00 08ffffffffffffffff";
    (* IEEE 754 LE (2.2.5.5.1.5) *)
    Run.eq ~show:Fun.id (tnv (Float `F4) (Float 1.0)) "6d04 00 040000803f";
    Run.eq ~show:Fun.id (tnv (Float `F8) (Float 1.0)) "6d08 00 08000000000000f03f");
  Run.register "tds: typeinfo decimal writer (DECIMALN 0x6A; sign 1 = nonnegative, len by precision, 2.2.5.5.1.6)"
    (fun () ->
    Run.eq ~show:Fun.id (tnv (Decimal (19, 4)) (Decimal { negative = true; digits = "123456"; scale = 4 }))
      "6a091304 00 090040e2010000000000";
    (* value scale 0 rescaled to the declared 4: 5 -> 50000 = 0xC350 *)
    Run.eq ~show:Fun.id (tnv (Decimal (19, 4)) (Decimal { negative = false; digits = "5"; scale = 0 }))
      "6a091304 00 090150c3000000000000";
    Run.eq ~show:Fun.id (tnv (Decimal (9, 0)) (Decimal { negative = true; digits = "0"; scale = 0 }))
      "6a050900 00 050100000000";
    Run.eq ~show:Fun.id (tnv (Decimal (28, 0)) (Decimal { negative = false; digits = "1"; scale = 0 }))
      "6a0d1c00 00 0d01010000000000000000000000";
    (* 10^38 - 1 = 0x4B3B4CA85A86C47A098A223FFFFFFFFF *)
    Run.eq ~show:Fun.id (tnv (Decimal (38, 0)) (Decimal { negative = false; digits = String.make 38 '9'; scale = 0 }))
      "6a112600 00 1101ffffffff3f228a097ac4865aa84c3b4b");
  Run.register "tds: typeinfo guid/date/datetime2/datetimeoffset writers (0x24, 0x28, 0x2A, 0x2B; 2.2.5.5.1.8)"
    (fun () ->
    Run.eq ~show:Fun.id (tnv Guid (Guid (String.init 16 Char.chr))) "2410 00 10000102030405060708090a0b0c0d0e0f";
    (* DATEN has no TYPE_VARLEN; value 3 bytes LE days: 738000 = 0x0B42D0 *)
    Run.eq ~show:Fun.id (tnv Date (Date 738000)) "28 00 03d0420b";
    (* time 5 bytes at scale 7, then 3-byte days *)
    Run.eq ~show:Fun.id (tnv (Datetime2 7) (Datetime2 { days = 1; ticks = 1L; scale = 7 }))
      "2a07 00 080100000000010000";
    (* value scale 0 rescaled to 3: 1 s -> 1000 = 0x03E8, 4 bytes *)
    Run.eq ~show:Fun.id (tnv (Datetime2 3) (Datetime2 { days = 1; ticks = 1L; scale = 0 })) "2a03 00 07e8030000010000";
    (* 86399 = 0x01517F in 3 bytes, date 0, offset -60 = 0xFFC4 *)
    Run.eq ~show:Fun.id
      (tnv (Datetimeoffset 0) (Datetimeoffset { days = 0; ticks = 86399L; scale = 0; offset_min = -60 }))
      "2b00 00 087f5101000000c4ff");
  Run.register "tds: typeinfo nvarchar/varchar/varbinary writers (0xE7, 0xA7, 0xA5; collation 09 04 D0 00 34)"
    (fun () ->
    Run.eq ~show:Fun.id (tnv (Nvarchar (Some 10)) (Text "h\xc3\xa9")) "e714000904d00034 ffff 04006800e900";
    Run.eq ~show:Fun.id (tnv (Nvarchar None) (Text "ab"))
      "e7ffff0904d00034 ffffffffffffffff feffffffffffffff040000006100620000000000";
    Run.eq ~show:Fun.id (tnv (Varchar (Some 5)) (Text "ab")) "a705000904d00034 ffff 02006162";
    Run.eq ~show:Fun.id (tnv (Varchar None) (Text "")) "a7ffff0904d00034 ffffffffffffffff feffffffffffffff00000000";
    Run.eq ~show:Fun.id (tnv (Varbinary (Some 3)) (Bytes "\x01\x02")) "a50300 ffff 02000102";
    Run.eq ~show:Fun.id (tnv (Varbinary None) (Bytes "\x01"))
      "a5ffff ffffffffffffffff feffffffffffffff010000000100000000");
  Run.register "tds: typeinfo PLP of a 10 KB text: UNKNOWN_PLP_LEN, chunks 8000/8000/4480, terminator (2.2.5.2.3)"
    (fun () ->
    let s = tv (Nvarchar None) (Text (String.make 10240 'a')) in
    Run.eq (String.length s) (8 + 4 + 8000 + 4 + 8000 + 4 + 4480 + 4);
    Run.eq ~show:hex (String.sub s 0 8) "\xfe\xff\xff\xff\xff\xff\xff\xff";
    Run.eq (u32 s 8) 8000;
    Run.eq (u32 s (12 + 8000)) 8000;
    Run.eq (u32 s (16 + 16000)) 4480;
    Run.eq (u32 s (20 + 20480)) 0;
    Run.eq (B.utf8_of_utf16le (String.sub s 12 8000 ^ String.sub s 8016 8000 ^ String.sub s 16020 4480))
      (String.make 10240 'a'));
  Run.register "tds: typeinfo read_type_info (write_type_info t) round trips every sqltype" (fun () ->
    List.iter
      (fun t ->
        let s = ti t in
        let c = B.cursor s in
        let i = Ty.read_type_info c in
        Run.eq (B.remaining c) 0;
        if Ty.sqltype_of_info i <> t then failwith ("round trip: " ^ Ty.declaration t);
        let coll = match t with Nvarchar _ | Varchar _ -> Ty.default_collation | _ -> "" in
        Run.eq ~show:hex i.collation coll)
      all_types);
  Run.register "tds: typeinfo reader: fixed, NUMERICN, MONEYN, TIMEN, NCHAR, NTEXT, XML; unknown byte fails" (fun () ->
    let rd h = let c = B.cursor (unhex h) in let i = Ty.read_type_info c in (i, B.remaining c) in
    let show (i : Ty.sqltype_info) =
      Printf.sprintf "%02x %d %d %d %s %b" i.token i.maxlen i.precision i.scale (hex i.collation) i.plp in
    let eq h want = let i, rest = rd h in Run.eq rest 0; Run.eq ~show:Fun.id (show i) want in
    eq "38" "38 4 0 0  false";
    eq "7f" "7f 8 0 0  false";
    eq "3e" "3e 8 0 0  false";
    eq "6c111c06" "6c 17 28 6  false";
    eq "6e08" "6e 8 0 0  false";
    eq "2904" "29 4 0 4  false";
    eq "ef0a000904d00034" "ef 10 0 0 0904d00034 false";
    eq "63ffffff7f0904d00034" "63 2147483647 0 0 0904d00034 false";
    eq "f100" "f1 65535 0 0  true";
    eq ("f101" ^ "016100" ^ "016200" ^ "01006300") "f1 65535 0 0  true";
    Run.eq (Ty.sqltype_of_info (fst (rd "6e08")) = Unsupported "money") true;
    Run.eq (Ty.sqltype_of_info (fst (rd "38")) = Int `I4) true;
    Run.fails (fun () -> Ty.read_type_info (B.cursor "\xF4"));
    Run.fails (fun () -> Ty.read_type_info (B.cursor "\xE7\xFF")));
  Run.register "tds: typeinfo property: decimal magnitude round trips for 1..38 digits" (fun () ->
    let st = Random.State.make [| 4 |] in
    let g = QCheck2.Gen.(pair (int_range 1 38) bool) in
    for _ = 1 to 500 do
      let n, neg = QCheck2.Gen.generate1 ~rand:st g in
      let digit i = if i = 0 then 1 + Random.State.int st 9 else Random.State.int st 10 in
      let digits = String.init n (fun i -> Char.chr (48 + digit i)) in
      let s = tv (Decimal (n, 0)) (Decimal { negative = neg; digits; scale = 0 }) in
      let neg', mag, len = read_decimal s in
      Run.eq len (Ty.decimal_len n);
      Run.eq neg' neg;
      Run.eq ~show:Fun.id mag digits
    done)

(* CP1252 varchar, encoder guards *)
let init () =
  init ();
  Run.register "tds: typeinfo varchar transcodes UTF-8 to CP1252; outside the code page is Error" (fun () ->
    let show = function Ok s -> hex s | Error e -> "Error " ^ e in
    Run.eq ~show (Ty.cp1252_of_utf8 "caf\xc3\xa9") (Ok "\x63\x61\x66\xE9");
    Run.eq ~show (Ty.cp1252_of_utf8 "\xe2\x82\xac") (Ok "\x80");
    (match Ty.cp1252_of_utf8 "\xe6\x97\xa5\xe6\x9c\xac" with
     | Error e -> Run.eq (String.length e > 0 && String.sub e 0 15 = "tds: U+65E5 is ") true
     | Ok _ -> failwith "expected Error");
    Run.eq ~show:Fun.id (tnv (Varchar (Some 5)) (Text "caf\xc3\xa9")) "a705000904d00034 ffff 0400636166e9";
    (match Rpc.encode_execute_sql ~tx:0L ~stmt:"s" ~params:[ ("@p1", Ty.Varchar None, Ty.Text "\xe6\x97\xa5") ] with
     | Error _ -> () | Ok _ -> failwith "expected Error");
    (* the decode direction round trips every high byte *)
    let high = String.init 128 (fun i -> Char.chr (0x80 + i)) in
    Run.eq ~show (Ty.cp1252_of_utf8 (Ty.utf8_of_cp1252 high)) (Ok high);
    Run.eq ~show:hex (Ty.utf8_of_cp1252 "\x80\x9F\xFF") "\xe2\x82\xac\xc5\xb8\xc3\xbf");
  Run.register "tds: rpc guards: wrapping ticks, non-finite floats, bad parameter names are Error" (fun () ->
    let err ps = match Rpc.encode_execute_sql ~tx:0L ~stmt:"s" ~params:ps with
      | Error _ -> () | Ok _ -> failwith "expected Error" in
    (* 2^62 * 10^7 wraps int64; the range check on the value's own scale (0) refuses it before scaling *)
    err [ ("@p1", Ty.Datetime2 7, Ty.Datetime2 { days = 0; ticks = 0x4000000000000000L; scale = 0 }) ];
    err [ ("@p1", Ty.Float `F8, Ty.Float Float.nan) ];
    err [ ("@p1", Ty.Float `F4, Ty.Float Float.infinity) ];
    err [ ("@p1 int,@x", Ty.Int `I4, Ty.Int 1L) ];
    err [ ("p1", Ty.Int `I4, Ty.Int 1L) ];
    err [ ("@1p", Ty.Int `I4, Ty.Int 1L) ];
    Run.eq (Result.is_ok (Rpc.encode_execute_sql ~tx:0L ~stmt:"s" ~params:[ ("@_a9", Ty.Int `I4, Ty.Int 1L) ])) true);
  Run.register "tds: typeinfo reader: scale over 7 is Failure" (fun () ->
    List.iter
      (fun t -> match Ty.read_type_info (B.cursor (String.make 1 (Char.chr t) ^ "\x08")) with
        | exception Failure _ -> () | _ -> failwith "expected Failure")
      [ 0x29; 0x2A; 0x2B ])

(* token stream (MS-TDS 2.2.7); fixtures are the 4.7 / 4.9 / 4.4 example payloads (after the
   8-byte packet header) and hand-built streams following 2.2.7.x *)
module Tk = Nl_rt_tds.Tds_tokens

(* 4.7 SQL Batch Server Response: COLMETADATA (1 col "bar" BIGVARCHR(3)) + ROW "foo" + DONE count 1 *)
let ex47 =
  unhex "81 0100 00000000 2000 A7 0300 0904D00034 03 620061007200 D1 0300 666F6F FD 1000 C100 0100000000000000"

(* 4.9 RPC Server Response: DONEINPROC (count 1) + RETURNSTATUS 0 + DONEPROC *)
let ex49 = unhex "FF 1100 C100 0100000000000000 79 00000000 FE 0000 E000 0000000000000000"

(* 4.4 Login Response: ENVCHANGE 1, INFO 5701, ENVCHANGE 7, ENVCHANGE 2, ENVCHANGE 4, INFO 5703, LOGINACK, DONE *)
let ex44 =
  unhex
    "E31B0001066D0061007300740065007200066D0061007300740065007200AB580045160000020025004300680061006E0067 \
     0065006400200064006100740061006200610073006500200063006F006E007400650078007400200074006F00200027006D \
     006100730074006500720027002E00000000000000E3080007050904D0003400E31700020A750073005F0065006E0067006C \
     0069007300680000E3130004043400300039003600043400300039003600AB5C0047160000010027004300680061006E0067 \
     006500640020006C0061006E00670075006100670065002000730065007400740069006E006700200074006F002000750073 \
     005F0065006E0067006C006900730068002E00000000000000AD36000172090002164D006900630072006F0073006F006600 \
     74002000530051004C0020005300650072007600650072000000000000000000FD000000000000000000000000"

let tk s = match Tk.tokens s with Ok ts -> ts | Error e -> failwith e
let tk_err s = match Tk.tokens s with Error e -> e | Ok _ -> failwith "expected Error"

(* a Length u16 token: type byte, u16 length, body *)
let lentok ty body = let b = Buffer.create 64 in B.w_u8 b ty; B.w_u16 b (String.length body); Buffer.add_string b body;
  Buffer.contents b

let done_tok ?(kind = 0xFD) status n =
  let b = Buffer.create 13 in B.w_u8 b kind; B.w_u16 b status; B.w_u16 b 0xC1; B.w_u64 b n; Buffer.contents b

let mk_done kind count =
  Tk.Done { kind; status = (if count = None then 0 else 0x10); cur_cmd = 0; count }

(* COLMETADATA for one NVARCHAR(max) column "v" *)
let cm_nvmax = unhex "81 0100 00000000 0100 E7 FFFF 0904D00034 01 7600"

let init () =
  init ();
  Run.register "tds: tokens 4.7 example: COLMETADATA + ROW + DONE count 1" (fun () ->
    match tk ex47 with
    | [ Col_metadata [ c ]; Row [ Some v ]; Done d ] ->
        Run.eq ~show:Fun.id c.name "bar";
        Run.eq c.typ.token 0xA7;
        Run.eq c.typ.maxlen 3;
        Run.eq ~show:hex c.typ.collation (unhex "0904D00034");
        Run.eq c.flags 0x20;
        Run.eq c.nullable false;
        Run.eq ~show:hex v "foo";
        Run.eq d.kind `Done;
        Run.eq d.status 0x10;
        Run.eq d.cur_cmd 0xC1;
        Run.eq d.count (Some 1L);
        Run.eq (Tk.done_more d || Tk.done_error d || Tk.done_attn d) false;
        Run.eq (Tk.final_count (tk ex47)) (Some 1L)
    | _ -> failwith "unexpected token shape");
  Run.register "tds: tokens 4.9 example: DONEINPROC count 1, RETURNSTATUS 0, DONEPROC" (fun () ->
    match tk ex49 with
    | [ Done a; Return_status 0l; Done p ] as ts ->
        Run.eq a.kind `Done_in_proc;
        Run.eq a.status 0x11;
        Run.eq a.count (Some 1L);
        Run.eq (Tk.done_more a) true;
        Run.eq p.kind `Done_proc;
        Run.eq p.cur_cmd 0xE0;
        Run.eq p.count None;
        Run.eq (Tk.final_count ts) (Some 1L)
    | _ -> failwith "unexpected token shape");
  Run.register "tds: tokens 4.4 login response: ENVCHANGE 1/7/2/4, INFO, LOGINACK, DONE" (fun () ->
    match tk ex44 with
    | [ Env_change (Database ("master", "master")); Info i1; Env_change (Collation coll); Env_change (Other 2);
        Env_change (Packet_size 4096); Info i2; Login_ack { version; prog }; Done d ] as ts ->
        Run.eq i1.number 5701l;
        Run.eq i1.state 2;
        Run.eq i1.cls 0;
        Run.eq ~show:Fun.id i1.text "Changed database context to 'master'.";
        Run.eq ~show:Fun.id i1.server "";
        Run.eq i1.line 0l;
        Run.eq i2.number 5703l;
        Run.eq ~show:Fun.id i2.text "Changed language setting to us_english.";
        Run.eq ~show:hex coll (unhex "0904D00034");
        Run.eq ~show:Fun.id version "72090002";
        Run.eq ~show:Fun.id prog "Microsoft SQL Server";
        Run.eq d.count None;
        Run.eq (Tk.final_count ts) None
    | _ -> failwith "unexpected token shape");
  Run.register "tds: tokens NBCROW over 9 columns, 2-byte null bitmap, fixed/variable/PLP mixed" (fun () ->
    (* columns: 0 INT4, 1 INTN(4), 2 NVARCHAR(20), 3 BIGVARBIN(10), 4 BIT, 5 INTN(8), 6 NVARCHAR(max), 7 FLTN(8),
       8 DECIMALN(18,2); NULL = 1, 3, 8 -> bitmap 0x0A 0x01 (LSB = column 0) *)
    let s =
      unhex
        "81 0900 00000000 0100 38 016100 00000000 0900 2604 016200 00000000 0900 E7 2800 0904D00034 016300 \
         00000000 0900 A5 0A00 016400 00000000 0000 32 016500 00000000 0900 2608 016600 \
         00000000 0900 E7 FFFF 0904D00034 016700 00000000 0900 6D08 016800 00000000 0900 6A 09 12 02 016900 \
         D2 0A01 01000000 0400 68006900 01 08 0102030405060708 FEFFFFFFFFFFFFFF 02000000 7800 02000000 7900 \
         00000000 08 000000000000F03F"
      ^ done_tok 0x10 1L
    in
    match tk s with
    | [ Col_metadata cs; Nbc_row vs; Done _ ] ->
        Run.eq (List.map (fun (c : Tk.column) -> c.name) cs) [ "a"; "b"; "c"; "d"; "e"; "f"; "g"; "h"; "i" ];
        Run.eq (List.map (fun (c : Tk.column) -> c.nullable) cs)
          [ true; true; true; true; false; true; true; true; true ];
        Run.eq (List.nth cs 8).typ.precision 18;
        Run.eq (List.nth cs 6).typ.plp true;
        Run.eq vs
          [ Some "\x01\x00\x00\x00"; None; Some "h\x00i\x00"; None; Some "\x01"; Some "\x01\x02\x03\x04\x05\x06\x07\x08";
            Some "x\x00y\x00"; Some "\x00\x00\x00\x00\x00\x00\xF0\x3F"; None ]
    | _ -> failwith "unexpected token shape");
  Run.register "tds: tokens PLP NVARCHAR(max): two chunks concatenate, PLP_NULL is None, bad length is Error" (fun () ->
    let row = unhex "D1 0400000000000000 02000000 6100 02000000 6200 00000000" in
    Run.eq (tk (cm_nvmax ^ row)) [ Col_metadata (match tk cm_nvmax with [ Col_metadata c ] -> c | _ -> []);
                                   Row [ Some "a\x00b\x00" ] ];
    (match tk (cm_nvmax ^ unhex "D1 FFFFFFFFFFFFFFFF") with
     | [ _; Row [ None ] ] -> () | _ -> failwith "expected NULL");
    (* a zero-length value is not NULL *)
    (match tk (cm_nvmax ^ unhex "D1 FEFFFFFFFFFFFFFF 00000000") with
     | [ _; Row [ Some "" ] ] -> () | _ -> failwith "expected empty");
    ignore (tk_err (cm_nvmax ^ unhex "D1 0500000000000000 02000000 6100 00000000")));
  Run.register "tds: tokens DONE_COUNT bit gates the count; final_count = last DONE/DONEINPROC count" (fun () ->
    (match tk (done_tok 0x10 3L) with [ Done d ] -> Run.eq d.count (Some 3L) | _ -> failwith "shape");
    (match tk (done_tok 0x00 3L) with [ Done d ] -> Run.eq d.count None | _ -> failwith "shape");
    (match tk (done_tok 0x20 0L) with [ Done d ] -> Run.eq (Tk.done_attn d) true | _ -> failwith "shape");
    (match tk (done_tok 0x02 0L) with [ Done d ] -> Run.eq (Tk.done_error d) true | _ -> failwith "shape");
    Run.eq (Tk.final_count [ mk_done `Done_in_proc (Some 2L); mk_done `Done_proc (Some 9L); mk_done `Done None ])
      (Some 2L);
    Run.eq (Tk.final_count [ mk_done `Done (Some 1L); mk_done `Done_in_proc (Some 2L) ]) (Some 2L);
    Run.eq (Tk.final_count [ mk_done `Done_proc (Some 9L) ]) None;
    Run.eq (Tk.final_count []) None);
  Run.register "tds: tokens ERROR 2627 with text, server, line" (fun () ->
    let text = "Violation of PRIMARY KEY constraint 'PK_t'. Cannot insert duplicate key in object 'dbo.t'." in
    let b = Buffer.create 256 in
    B.w_i32 b 2627; B.w_u8 b 1; B.w_u8 b 14; B.w_us_varchar b text; B.w_b_varchar b "srv"; B.w_b_varchar b "p";
    B.w_i32 b 7;
    match tk (lentok 0xAA (Buffer.contents b) ^ done_tok 0x02 0L) with
    | [ Error m; Done d ] ->
        Run.eq m { Tk.number = 2627l; state = 1; cls = 14; text; server = "srv"; proc = "p"; line = 7l };
        Run.eq (Tk.done_error d) true
    | _ -> failwith "unexpected token shape");
  Run.register "tds: tokens ENVCHANGE 4 / 8 / 9 / 10 / 18 / 20 / other" (fun () ->
    let env body = lentok 0xE3 body in
    let pkt = let b = Buffer.create 32 in B.w_u8 b 4; B.w_b_varchar b "8192"; B.w_b_varchar b "4096"; Buffer.contents b in
    Run.eq
      (tk
         (env pkt
         ^ env (unhex "08 08 8877665544332211 00")
         ^ env (unhex "09 00 08 0100000000000000")
         ^ env (unhex "0A 00 08 0200000000000000")
         ^ env (unhex "12 00 00")
         ^ env (unhex "14 0000 00 0000 0000")
         ^ env (unhex "11 08 0100000000000000 00")))
      [ Env_change (Packet_size 8192); Env_change (Begin_tx 0x1122334455667788L); Env_change (Commit_tx 1L);
        Env_change (Rollback_tx 2L); Env_change Reset_ack; Env_change Routing; Env_change (Other 17) ];
    ignore (tk_err (env (unhex "08 04 01020304 00"))));
  Run.register "tds: tokens FEATUREEXTACK, ORDER, COLINFO, TABNAME, RETURNVALUE consumed" (fun () ->
    Run.eq
      (tk
         (unhex "AE 0A 01000000 AB 04 00000000 FF"
         ^ lentok 0xA9 (unhex "0100")
         ^ lentok 0xA5 (unhex "010100")
         ^ lentok 0xA4 (unhex "01 0100 7400")
         (* RETURNVALUE: ordinal 1, "@o", status 1, usertype 0, flags 1, INTN(4), value 4 bytes *)
         ^ unhex "AC 0100 02 40006F00 01 00000000 0100 26 04 04 2A000000"
         ^ done_tok ~kind:0xFE 0 0L))
      [ Feature_ext_ack [ (0x0A, "\xAB"); (0x04, "") ]; Order; Col_info; Tab_name; Return_value;
        mk_done `Done_proc None |> (function Tk.Done d -> Tk.Done { d with cur_cmd = 0xC1 } | t -> t) ]);
  Run.register "tds: tokens errors: unknown token, ROW before COLMETADATA, truncation anywhere" (fun () ->
    let e = tk_err (unhex "01") in
    Run.eq ~show:Fun.id (String.sub e 0 18) "token 0x01 unknown";
    ignore (tk_err (unhex "D1 0300 666F6F"));
    (* a ROW cut inside its value, and every proper prefix of every example that ends mid-token *)
    let cut = String.sub ex47 0 (String.length ex47 - 14) in
    Run.eq ~show:Fun.id (String.sub (tk_err cut) 0 9) "truncated";
    (* a proper prefix decodes only when it ends on a token boundary (4.7: 24 / 30; 4.9: 13 / 18) *)
    List.iter
      (fun (s, ok) ->
        for n = 1 to String.length s - 1 do
          Run.eq ~show:string_of_int (if Result.is_ok (Tk.tokens (String.sub s 0 n)) then n else -n)
            (if List.mem n ok then n else -n)
        done)
      [ (ex47, [ 24; 30 ]); (ex49, [ 13; 18 ]) ];
    for n = 1 to String.length ex44 - 1 do ignore (Tk.tokens (String.sub ex44 0 n)) done)

(* value decoders; TYPE_INFO fixtures read by Tds_types.read_type_info, value bytes per MS-TDS 2.2.5.5.1.x *)
module V = Nl_rt_tds.Tds_values

let ri h = Ty.read_type_info (B.cursor (unhex h))
let show_r = function Ok (Some s) -> "Ok " ^ s | Ok None -> "Ok None" | Error e -> "Error " ^ e
let dec ti v = V.decode (ri ti) (Some (unhex v))
let ok s = Ok (Some s)
let err r = match r with Error e -> e | Ok _ -> "not an error"
let utf8_coll = "0904D00400" (* LCID 0x0409, ColFlags fIgnoreCase|fIgnoreKana|fIgnoreWidth|fUTF8, SortId 0 *)

(* test-side inverse of the decoder's civil_from_days (days since 0001-01-01) *)
let days_of_civil y m d =
  let y = if m <= 2 then y - 1 else y in
  let era = y / 400 in
  let yoe = y - (era * 400) in
  let doy = ((153 * (if m > 2 then m - 3 else m + 9)) + 2) / 5 + d - 1 in
  let doe = (yoe * 365) + (yoe / 4) - (yoe / 100) + doy in
  (era * 146097) + doe - 306

let init () =
  init ();
  Run.register "tds: values one fixture per type (2.2.5.5.1.1-8)" (fun () ->
    let cases =
      [ (* 2.2.5.5.1.1 integers / bit *)
        ("32", "01", ok "true"); ("6801", "00", ok "false"); ("30", "FF", ok "255"); ("2601", "80", ok "128");
        ("34", "FEFF", ok "-2"); ("38", "2A000000", ok "42"); ("7F", "FFFFFFFFFFFFFFFF", ok "-1");
        ("2608", "0000000000000080", ok "-9223372036854775808"); ("2604", "FFFFFF7F", ok "2147483647");
        (* 2.2.5.5.1.5 floats *)
        ("3E", "000000000000F03F", ok "1"); ("3B", "0000C03F", ok "1.5"); ("6D08", "9A9999999999B93F", ok "0.1"); ("3E", "555555555555D53F", ok "0.3333333333333333");
        (* float4: shortest %.Ng (N <= 9) that rounds back to the same float32 *)
        ("3B", "CDCCCC3D", ok "0.1"); ("6D04", "0000C03F", ok "1.5"); ("3B", "FFFF7F7F", ok "3.4028235e+38");
        ("3E", "000000000000F87F", Error "non-finite float"); ("6D04", "0000807F", Error "non-finite float");
        (* 2.2.5.5.1.6 decimals: sign 0 = negative, LE magnitude; 38 digits never overflow *)
        ("6A 11 26 04", "00 08E20100 000000000000000000000000", ok "-12.3400");
        ("6A 05 05 04", "01 32000000", ok "0.0050"); ("6C 05 09 00", "01 39300000", ok "12345");
        ("6C 11 26 00", "01 FFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFF", ok "340282366920938463463374607431768211455");
        ("6A 09 12 02", "00 0000000000000000", ok "0.00");
        (* 2.2.5.5.1.4 money: high i32 then low u32, x 10^4 *)
        ("3C", "FFFFFFFF F0D8FFFF", ok "-1.0000"); ("6E08", "01000000 00000000", ok "429496.7296");
        ("7A", "08E20100", ok "12.3400"); ("6E04", "FFFFFFFF", ok "-0.0001");
        ("3C", "00000080 00000000", ok "-922337203685477.5808");
        (* 2.2.5.5.1.7 guid: first three groups LE *)
        ("2410", "33221100 5544 7766 8899 AABBCCDDEEFF", ok "00112233-4455-6677-8899-AABBCCDDEEFF");
        (* 2.2.5.5.1.8 date / time / datetime2 / datetimeoffset *)
        ("28", "5C4A0B", ok "2026-11-13"); ("28", "000000", ok "0001-01-01"); ("28", "DAB937", ok "9999-12-31");
        (* anchors independent of the decoder: 2000-03-01 = 730179 (checked with date -u); 2024-02-29 = 365*2023 +
           2023/4 - 2023/100 + 2023/400 (= 738885, days before 2024-01-01) + 31 + 28 = 738944 = 0x0B4680 *)
        ("28", "43240B", ok "2000-03-01"); ("28", "80460B", ok "2024-02-29");
        ("28", "DBB937", Error "date: day 3652059 out of range");
        ("2907", "872277EB81", ok "15:30:00.123456"); ("2900", "100E00", ok "01:00:00");
        ("2A03", "3B715303 5C4A0B", ok "2026-11-13 15:30:00.123000");
        ("2B06", "006EF0FD0C 5C4A0B D4FE", ok "2026-11-13 10:30:00.000000-05:00");
        ("2B06", "004827AD01 5C4A0B D4FE", ok "2026-11-12 21:00:00.000000-05:00");
        ("2B00", "100E00 5C4A0B 4A01", ok "2026-11-13 06:30:00+05:30");
        ("2B06", "006EF0FD0C 5C4A0B 0000", ok "2026-11-13 15:30:00.000000+00:00");
        ("2B06", "006EF0FD0C 5C4A0B 4903", Error "datetimeoffset: offset 841 minutes");
        (* 2.2.5.5.1.2 datetime: days since 1900 + 1/300 s ticks rounded to ms; smalldatetime: days + minutes *)
        ("3D", "01B50000 A26EFF00", ok "2026-11-13 15:30:00.007"); ("6F08", "462EFFFF 00000000", ok "1753-01-01 00:00:00.000");
        ("3D", "00000000 FF818B01", ok "1900-01-01 23:59:59.997");
        ("3A", "01B5 A203", ok "2026-11-13 15:30:00"); ("6F04", "0000 0000", ok "1900-01-01 00:00:00");
        (* 2.2.5.5.1.3 strings *)
        ("E7 2800 0904D00034", "68006900", ok "hi"); ("EF 0800 0904D00034", "3DD800DE", ok "\xF0\x9F\x98\x80");
        ("A7 2800 0904D00034", "80 9F 41", ok "\xE2\x82\xAC\xC5\xB8A");
        ("AF 0A00 0904D00000", "E9", ok "\xC3\xA9");
        ("A7 2800 " ^ utf8_coll, "E282AC", ok "\xE2\x82\xAC");
        (* fUTF8 bytes are validated: overlong, surrogate, past U+10FFFF, truncated *)
        ("A7 2800 " ^ utf8_coll, "C0AF", Error "malformed UTF-8"); ("A7 2800 " ^ utf8_coll, "EDA080", Error "malformed UTF-8");
        ("A7 2800 " ^ utf8_coll, "F4908080", Error "malformed UTF-8"); ("A7 2800 " ^ utf8_coll, "E282", Error "malformed UTF-8");
        ("A7 2800 1904D00000", "C0", Error "code page: LCID 0x0419/SortId 0");
        ("A7 2800 0904D0001E", "41", Error "code page: LCID 0x0409/SortId 30");
        (* binary types are \x and two lowercase hex digits per byte; empty is "\x" *)
        ("A5 0A00", "0102", ok "\\x0102"); ("AD 0200", "0102", ok "\\x0102");
        ("A5 0A00", "", ok "\\x"); ("A5 0A00", "00ABFF", ok "\\x00abff");
        (* refused types *)
        ("F1 00", "FFFE3C00", Error "unsupported: xml") ]
    in
    List.iter (fun (ti, v, want) -> Run.eq ~show:show_r (dec ti v) want) cases;
    (* NULL is Ok None for every type *)
    List.iter (fun (ti, _, _) -> Run.eq ~show:show_r (V.decode (ri ti) None) (Ok None)) cases;
    (* wrong lengths and bad UTF-16 are Errors, never exceptions *)
    List.iter
      (fun (ti, v) -> match dec ti v with Error _ -> () | r -> failwith (ti ^ ": " ^ show_r r))
      [ ("38", "0102"); ("6A 05 05 04", "01 3200"); ("6A 05 05 04", "02 32000000"); ("2410", "00"); ("28", "0000");
        ("2907", "872277EB"); ("2900", "805101"); ("3D", "00"); ("3A", "0000 A005"); ("E7 2800 0904D00034", "00D8");
        ("E7 2800 0904D00034", "410") ]);
  Run.register "tds: values binary: the 256 byte values read as \\x hex and the param side's hex text gives them back" (fun () ->
    (* the reply text is the one Nl_rt_mssql_values.encode accepts for a varbinary parameter *)
    let bytes = String.init 256 Char.chr in
    let want = "\\x" ^ String.concat "" (List.init 256 (Printf.sprintf "%02x")) in
    List.iter
      (fun ti ->
        let r = V.decode (ri ti) (Some bytes) in
        Run.eq ~show:show_r r (ok want);
        match r with
        | Ok (Some t) -> (
            match Nl_rt_mssql_values.encode (Nl_rt.Sql.Varbinary None) (Some t) with
            | Ok (Ty.Bytes b) -> Run.eq ~show:String.escaped b bytes
            | _ -> failwith (ti ^ ": the param side refused the reply text"))
        | _ -> ())
      [ "A5 4001"; "AD 0001"; "A5 FFFF" ];
    Run.eq ~show:show_r (V.decode (ri "A5 FFFF") None) (Ok None));
  Run.register "tds: values PLP VARBINARY(max) split over two chunks decodes whole; PLP NULL is Ok None" (fun () ->
    let cm = unhex "81 0100 00000000 0100 A5 FFFF 01 7600" in
    let data = String.init 700 (fun i -> Char.chr ((i * 7) land 0xFF)) in
    let row = Buffer.create 1024 in
    B.w_u8 row 0xD1; B.w_u64 row (Int64.of_int (String.length data));
    B.w_u32 row 300; Buffer.add_string row (String.sub data 0 300);
    B.w_u32 row 400; Buffer.add_string row (String.sub data 300 400);
    B.w_u32 row 0;
    let want = "\\x" ^ String.concat "" (List.init 700 (fun i -> Printf.sprintf "%02x" (Char.code data.[i]))) in
    (match tk (cm ^ Buffer.contents row ^ done_tok 0x10 1L) with
     | [ Col_metadata [ c ]; Row [ v ]; Done _ ] -> Run.eq ~show:show_r (V.decode c.typ v) (ok want)
     | _ -> failwith "unexpected token shape");
    match tk (cm ^ unhex "D1 FFFFFFFFFFFFFFFF" ^ done_tok 0x10 1L) with
    | [ Col_metadata [ c ]; Row [ v ]; Done _ ] -> Run.eq ~show:show_r (V.decode c.typ v) (Ok None)
    | _ -> failwith "unexpected token shape");
  Run.register "tds: values PLP NVARCHAR(max) straddling a packet boundary decodes whole" (fun () ->
    let text = String.concat "" (List.init 100 (fun i -> Printf.sprintf "\xC3\xA4%02d\xE2\x82\xAC" i)) in
    let u = B.utf16le_of_utf8 text in
    let row = Buffer.create 1024 in
    B.w_u8 row 0xD1; B.w_u64 row (Int64.of_int (String.length u));
    B.w_u32 row 300; Buffer.add_string row (String.sub u 0 300);
    B.w_u32 row (String.length u - 300); Buffer.add_string row (String.sub u 300 (String.length u - 300));
    B.w_u32 row 0;
    let reply = cm_nvmax ^ Buffer.contents row ^ done_tok 0x10 1L in
    let ps = P.encode_message P.Reply ~status:0 ~packet_size:512 reply in
    Run.eq ~show:string_of_int (List.length ps) 2;
    let _, body = P.read_message (reader (String.concat "" ps)) in
    match tk body with
    | [ Col_metadata [ c ]; Row [ v ]; Done _ ] -> Run.eq ~show:show_r (V.decode c.typ v) (ok text)
    | _ -> failwith "unexpected token shape");
  Run.register "tds: tokens TEXT/NTEXT/IMAGE and SSVARIANT rows" (fun () ->
    (* 2.2.7.4: TEXT / NTEXT carry LONGLEN + COLLATION + TableName; IMAGE LONGLEN + TableName; SSVARIANT LONGLEN.
       2.2.7.20: TEXT/NTEXT/IMAGE values are TextPointer B_VARBYTE, Timestamp 8 bytes, Data LONGLEN *)
    let tbl = "01 0100 7400" in
    let s =
      unhex
        ("81 0500 00000000 0900 23 FFFFFF7F 0904D00034 " ^ tbl ^ " 016100 \
          00000000 0900 63 FFFFFF7F 0904D00034 " ^ tbl ^ " 016200 \
          00000000 0900 22 FFFFFF7F " ^ tbl ^ " 016300 \
          00000000 0900 62 1F1F0000 016400 \
          00000000 0900 23 FFFFFF7F 0904D00034 " ^ tbl ^ " 016500 \
          D1 10 00112233445566778899AABBCCDDEEFF 0102030405060708 03000000 80 6F 6B \
          10 00112233445566778899AABBCCDDEEFF 0102030405060708 04000000 6F006B00 \
          10 00112233445566778899AABBCCDDEEFF 0102030405060708 02000000 0102 \
          06000000 3800 2A000000 \
          00")
      ^ done_tok 0x10 1L
    in
    match tk s with
    | [ Col_metadata cs; Row vs; Done _ ] ->
        Run.eq vs [ Some "\x80ok"; Some "o\x00k\x00"; Some "\x01\x02"; Some "\x38\x00\x2A\x00\x00\x00"; None ];
        let ds = List.map2 (fun (c : Tk.column) v -> V.decode c.typ v) cs vs in
        Run.eq ~show:(fun l -> String.concat "; " (List.map show_r l))
          (List.filteri (fun i _ -> i <> 3) ds)
          [ ok "\xE2\x82\xACok"; ok "ok"; ok "\\x0102"; Ok None ];
        Run.eq ~show:Fun.id (err (List.nth ds 3)) "unsupported: sql_variant"
    | _ -> failwith "unexpected token shape");
  Run.register "tds: values properties: INTN and DATEN round trip through write_value" (fun () ->
    let st = Random.State.make [| 6 |] in
    let raw t v = String.sub (tv t v) 1 (String.length (tv t v) - 1) (* drop the BYTELEN length byte *) in
    let info t = Ty.read_type_info (B.cursor (ti t)) in
    let sizes = [ (`I1, 0L, 255L); (`I2, -32768L, 32767L); (`I4, -2147483648L, 2147483647L); (`I8, Int64.min_int, Int64.max_int) ] in
    for _ = 1 to 500 do
      let k, lo, hi = List.nth sizes (Random.State.int st 4) in
      let v =
        if k = `I8 then QCheck2.Gen.generate1 ~rand:st QCheck2.Gen.int64
        else Int64.add lo (Int64.of_int (QCheck2.Gen.generate1 ~rand:st (QCheck2.Gen.int_range 0 (Int64.to_int (Int64.sub hi lo)))))
      in
      let t : Ty.sqltype = Int k in
      Run.eq ~show:show_r (V.decode (info t) (Some (raw t (Ty.Int v : Ty.value)))) (ok (Int64.to_string v))
    done;
    for _ = 1 to 500 do
      let d = QCheck2.Gen.generate1 ~rand:st (QCheck2.Gen.int_range 0 3652058) in
      match V.decode (info (Date : Ty.sqltype)) (Some (raw (Date : Ty.sqltype) (Date d : Ty.value))) with
      | Ok (Some s) ->
          Run.eq ~show:Fun.id (String.sub s 4 1 ^ String.sub s 7 1) "--";
          let y = int_of_string (String.sub s 0 4) and m = int_of_string (String.sub s 5 2)
          and dd = int_of_string (String.sub s 8 2) in
          Run.eq ~show:string_of_int (days_of_civil y m dd) d
      | r -> failwith (show_r r)
    done)

let init () =
  init ();
  Run.register "tds: values property: float4 text parses back to the same float32 bits" (fun () ->
    let st = Random.State.make [| 32 |] in
    let info = ri "3B" in
    for _ = 1 to 2000 do
      let bits = QCheck2.Gen.generate1 ~rand:st QCheck2.Gen.int32 in
      let x = Int32.float_of_bits bits in
      if Float.is_finite x then begin
        let b = Buffer.create 4 in
        B.w_i32 b (Int32.to_int bits);
        match V.decode info (Some (Buffer.contents b)) with
        | Ok (Some s) -> Run.eq ~show:Int32.to_string (Int32.bits_of_float (float_of_string s)) bits
        | r -> failwith (show_r r)
      end
    done)
