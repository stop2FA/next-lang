(* the connection and the client state machine (MS-TDS 3.2.5.1-3.2.5.9) over an Eio flow *)
module P = Tds_packet
module K = Tds_tokens

type transport = Fd of Unix.file_descr | Net of string * int

type config = {
  tls : Tds_tls.mode;
  trust : Tds_tls.trust;
  login : Tds_login7.login;
  packet_size : int;
  login_timeout_s : float;
}

type reply = {
  columns : K.column list;
  rows : string option list list;
  count : int64 option;
  messages : K.msg list;
  result_sets : int;
  sets : (K.column list * string option list list) list;
}

type error = Transport of string | Server of K.msg | Protocol of string | Tls of string

(* 3.2.5: the post-login client states; [Final] is reached on close or on a fatal failure *)
type phase = Logged_in | Sent_request | Sent_attention | Final

type flow = [ Eio.Flow.two_way_ty | Eio.Resource.close_ty ] Eio.Resource.t

type session = {
  flow : flow;
  timeout : 'a. float -> (unit -> 'a) -> 'a option;
  wlock : Eio.Mutex.t;  (* one writer at a time: an ATTENTION never splits a request's packets *)
  cond : Eio.Condition.t;  (* broadcast when a reader stops or the phase leaves Sent_request/Sent_attention *)
  inbuf : Buffer.t;  (* plaintext input; bytes before [start] are consumed *)
  mutable start : int;
  mutable tls : Tls.Engine.state option;  (* Some: every byte on the flow is a TLS record *)
  mutable peer_closed : bool;  (* TLS close_notify seen *)
  mutable packet_size : int;
  mutable tx : int64;
  mutable phase : phase;
  mutable reader : bool;  (* a fiber is reading a response *)
  mutable reset_pending : bool;
  mutable reset_inflight : bool;  (* the request in flight carried RESETCONNECTION, no ENVCHANGE 18 seen yet *)
  mutable broken : bool;
}

exception Fail of error

let fail e = raise (Fail e)

(* the caps on one response (all its messages); no unbounded reassembly. The
   bytes are capped too, and each packet's Length is checked against the packet size. *)
let max_packets = 65536
let max_response_bytes = 256 * 1024 * 1024

type budget = { mutable packets : int; mutable bytes : int }

let budget () = { packets = max_packets; bytes = max_response_bytes }
let cancel_timeout_s = 5.0

let write_raw s bytes = Eio.Flow.copy_string bytes s.flow

let refill s =
  if s.peer_closed then raise End_of_file;
  let cs = Cstruct.create 16384 in
  let n = Eio.Flow.single_read s.flow cs in
  let raw = Cstruct.to_string ~len:n cs in
  (* the TLS state is read only after the read returned: a concurrent writer's [wrap] is never overwritten *)
  match s.tls with
  | None -> Buffer.add_string s.inbuf raw
  | Some st -> (
      match Tds_tls.unwrap st raw with
      | Ok i ->
          s.tls <- Some i.state;
          Buffer.add_string s.inbuf i.data;
          if i.closed then s.peer_closed <- true;
          Option.iter (fun r -> Eio.Mutex.use_ro s.wlock (fun () -> write_raw s r)) i.response
      | Error (m, alert) ->
          (try write_raw s alert with _ -> ());
          fail (Tls m))

(* one reassembled message; nothing is consumed until it is complete, so a fiber cancelled mid-message leaves the
   buffer intact for [cancel] to drain. [budget] counts packets (each packet is exactly two [read] calls: the header,
   then the body) and body bytes. Every packet must be a [Reply] (0x04) unless [~any_type] (the TLS
   handshake flights), and its Length must not exceed [limit]. *)
let read_msg ?(any_type = false) ~limit s budget =
  let pos = ref s.start and calls = ref 0 in
  let read n =
    incr calls;
    let header = !calls land 1 = 1 in
    if header then begin
      budget.packets <- budget.packets - 1;
      if budget.packets < 0 then fail (Protocol "message too long")
    end
    else begin
      budget.bytes <- budget.bytes - n;
      if budget.bytes < 0 then fail (Protocol "response too large")
    end;
    while Buffer.length s.inbuf - !pos < n do refill s done;
    let r = Buffer.sub s.inbuf !pos n in
    pos := !pos + n;
    if header && n = 8 then begin
      let ty = String.get_uint8 r 0 and len = String.get_uint16_be r 2 in
      if (not any_type) && ty <> P.ptype_to_int P.Reply then fail (Protocol (Printf.sprintf "unexpected packet type 0x%02X" ty));
      let limit = limit () in
      if len > limit then fail (Protocol (Printf.sprintf "packet length %d exceeds the packet size %d" len limit))
    end;
    r
  in
  let m = P.read_message read in
  s.start <- !pos;
  let len = Buffer.length s.inbuf in
  if s.start = len then begin
    if len > 1 lsl 20 then Buffer.reset s.inbuf else Buffer.clear s.inbuf;
    s.start <- 0
  end
  else if s.start > 65536 && 2 * s.start > len then begin
    let rest = Buffer.sub s.inbuf s.start (len - s.start) in
    Buffer.reset s.inbuf;
    Buffer.add_string s.inbuf rest;
    s.start <- 0
  end;
  m

(* 3.2.5.1 Final state: shut down first so a fiber blocked in a read wakes with EOF, then close *)
let kill s =
  s.broken <- true;
  if s.phase <> Final then begin
    s.phase <- Final;
    (try Eio.Flow.shutdown s.flow `All with _ -> ());
    try Eio.Resource.close s.flow with _ -> ()
  end;
  Eio.Condition.broadcast s.cond

let send s packets =
  match
    Eio.Mutex.use_ro s.wlock (fun () ->
        let out =
          match s.tls with
          | None -> String.concat "" packets
          | Some _ ->
              (* one TLS record per TDS packet: SQL Server closes the connection on a record that carries more
                 than one (so a request is sent as one record per packet) *)
              String.concat ""
                (List.map
                   (fun p ->
                     match Tds_tls.wrap (Option.get s.tls) p with
                     | Ok (st', r) ->
                         s.tls <- Some st';
                         r
                     | Error m -> fail (Tls m))
                   packets)
        in
        write_raw s out)
  with
  | () -> ()
  | exception e ->
      (* a request cut mid-write leaves the server mid-message: the stream cannot be resynchronised *)
      kill s;
      raise e

let adopt_packet_size s n =
  if n < 512 || n > 32767 then fail (Protocol (Printf.sprintf "ENVCHANGE packet size %d outside 512..32767" n));
  s.packet_size <- n

(* exceptions of the I/O layer as errors; [None] for cancellation and anything unexpected (re-raised) *)
let classify = function
  | Fail e -> Some e
  | End_of_file -> Some (Transport "connection closed by the server")
  | Eio.Io _ as e -> Some (Transport (Printexc.to_string e))
  | Unix.Unix_error (e, f, _) -> Some (Transport (f ^ ": " ^ Unix.error_message e))
  | Failure m | Invalid_argument m -> Some (Protocol m)
  | _ -> None

(* a closed session is broken, so a pool testing [broken] never reuses it *)
let close s =
  s.broken <- true;
  if s.phase <> Final then begin
    s.phase <- Final;
    (try Eio.Flow.shutdown s.flow `All with _ -> ());
    (try Eio.Resource.close s.flow with _ -> ());
    Eio.Condition.broadcast s.cond
  end

let broken s = s.broken
let set_tx s d = s.tx <- d
let reset s = s.reset_pending <- true

(* {1 Login: 3.2.5.2 Sent Initial PRELOGIN, 3.2.5.3 Sent TLS/SSL Negotiation, Sent LOGIN7} *)

let first_error ts = List.find_map (function K.Error m -> Some m | _ -> None) ts

(* before LOGINACK the server may already use the packet size its ENVCHANGE 4 will name: the largest legal size *)
let login_limit () = 32767

(* plaintext bytes still buffered when TLS starts (or stops) would be served as if they had come
   through the TLS layer, so an on-path attacker could append a forged reply to a genuine handshake flight *)
let expect_drained s =
  if s.start <> Buffer.length s.inbuf then fail (Tls "unexpected plaintext after the TLS handshake")

let login s (cfg : config) ~peer_name =
  let enc = (Tds_tls.client_encryption cfg.tls :> Tds_prelogin.encryption) in
  send s (P.encode_message P.Prelogin ~status:0 ~packet_size:s.packet_size (Tds_prelogin.encode ~encryption:enc ~version:(1, 0)));
  let _, payload = read_msg ~limit:login_limit s (budget ()) in
  let pre = match Tds_prelogin.decode payload with Ok r -> r | Error m -> fail (Protocol ("PRELOGIN reply: " ^ m)) in
  let neg = match Tds_tls.negotiate cfg.tls ~server:pre.encryption with Ok n -> n | Error m -> fail (Tls m) in
  (match neg with
   | `Clear -> ()
   | `Login_only | `Full -> (
       let conf = match Tds_tls.client_config cfg.trust ~peer_name with Ok c -> c | Error m -> fail (Tls m) in
       (* 3.2.5.3: each TLS flight is the payload of a 0x12 PRELOGIN message, both ways *)
       let send_rec r = send s (P.encode_message P.Prelogin ~status:0 ~packet_size:s.packet_size r) in
       (* 2.2.6.5: TDS 7.4 servers SHOULD send the flights in 0x12 packets, earlier versions in 0x04 *)
       let recv () = snd (read_msg ~any_type:true ~limit:login_limit s (budget ())) in
       match Tds_tls.handshake ~send:send_rec ~recv conf with
       | Ok (st, early) ->
           expect_drained s;
           Buffer.clear s.inbuf;
           s.start <- 0;
           s.tls <- Some st;
           Buffer.add_string s.inbuf early
       | Error m -> fail (Tls m)));
  send s (P.encode_message P.Login7 ~status:0 ~packet_size:s.packet_size (Tds_login7.encode cfg.login));
  (* 2.2.6.5 "encrypt login packet only": the LOGIN7 message went encrypted, the rest of the session is clear;
     with [`Full] (client ON, or client OFF and server ON or REQ) the TLS
     state stays *)
  if neg = `Login_only then begin
    (* nothing decrypted may be carried into the clear session either *)
    expect_drained s;
    s.tls <- None
  end;
  let _, payload = read_msg ~limit:login_limit s (budget ()) in
  let ts = match K.tokens payload with Ok ts -> ts | Error m -> fail (Protocol ("login reply: " ^ m)) in
  (match first_error ts with Some m -> fail (Server m) | None -> ());
  (* ENVCHANGE 20 (routing) is refused *)
  if List.exists (function K.Env_change K.Routing -> true | _ -> false) ts then fail (Protocol "routing is not supported");
  List.iter (function K.Env_change (K.Packet_size n) -> adopt_packet_size s n | _ -> ()) ts;
  if not (List.exists (function K.Login_ack _ -> true | _ -> false) ts) then fail (Protocol "login reply without LOGINACK")

let now clock = Eio.Time.now clock

(* every Net failure is an Error, and the TCP connect counts against login_timeout_s *)
let open_flow ~sw ~net ~clock transport (cfg : config) =
  match transport with
  | Fd fd -> Ok ((Eio_unix.Net.import_socket_stream ~sw ~close_unix:true fd :> flow), None)
  | Net (host, port) -> (
      let attempt () =
        match Eio.Net.getaddrinfo_stream ~service:(string_of_int port) net host with
        | [] -> Error (Transport (Printf.sprintf "%s: no address" host))
        | addr :: _ -> Ok ((Eio.Net.connect ~sw net addr :> flow), Some host)
      in
      match Eio.Time.with_timeout_exn clock cfg.login_timeout_s attempt with
      | r -> r
      | exception Eio.Time.Timeout -> Error (Transport "login timeout")
      | exception (Eio.Cancel.Cancelled _ as e) -> raise e
      | exception e -> Error (Transport (Printf.sprintf "%s:%d: %s" host port (Printexc.to_string e))))

let connect ~sw ~net ~clock transport (cfg : config) =
  let t0 = now clock in
  match open_flow ~sw ~net ~clock transport cfg with
  | Error e -> Error e
  | Ok (flow, peer_name) -> (
      let s =
        {
          flow;
          timeout =
            (fun d f -> match Eio.Time.with_timeout_exn clock d f with v -> Some v | exception Eio.Time.Timeout -> None);
          wlock = Eio.Mutex.create ();
          cond = Eio.Condition.create ();
          inbuf = Buffer.create 4096;
          start = 0;
          tls = None;
          peer_closed = false;
          packet_size = cfg.packet_size;
          tx = 0L;
          phase = Logged_in;
          reader = false;
          reset_pending = false;
          reset_inflight = false;
          broken = false;
        }
      in
      let checked =
        if cfg.tls = Tds_tls.Strict then Error (Tls "strict mode (TDS 8) is not supported")
        else if cfg.packet_size < 512 || cfg.packet_size > 32767 then
          Error (Protocol (Printf.sprintf "packet size %d outside 512..32767" cfg.packet_size))
        else
          let left = cfg.login_timeout_s -. (now clock -. t0) in
          match s.timeout (Float.max 0. left) (fun () -> login s cfg ~peer_name) with
          | Some () -> Ok s
          | None -> Error (Transport "login timeout")
          | exception (Eio.Cancel.Cancelled _ as e) -> close s; raise e
          | exception e -> ( match classify e with Some err -> Error err | None -> close s; raise e)
      in
      match checked with
      | Ok s -> Ok s
      | Error e ->
          close s;
          Error e)

(* {1 Requests: 3.2.5.5 Logged In, 3.2.5.7 Sent Client Request, 3.2.5.9 Sent Attention} *)

let has_sub hay needle =
  let n = String.length needle and h = String.length hay in
  let rec go i = i + n <= h && (String.sub hay i n = needle || go (i + 1)) in
  go 0

(* when a discarded message does not parse (its ROWs' COLMETADATA came in an earlier message),
   it is an acknowledgement only if its last 13 bytes parse as one final DONE (0xFD, DONE_ATTN, no DONE_MORE) and
   the bytes before them parse, or fail only for want of that COLMETADATA *)
let tail_done_attn payload =
  let n = String.length payload in
  n >= 13
  && (match K.tokens (String.sub payload (n - 13) 13) with
      | Ok [ K.Done d ] -> d.kind = `Done && K.done_attn d && not (K.done_more d)
      | _ -> false)
  && (n = 13
     || match K.tokens (String.sub payload 0 (n - 13)) with
        | Ok _ -> true
        | Error m -> has_sub m "ROW before any COLMETADATA")

let attn_in payload toks =
  match toks with
  | Ok ts -> List.exists (function K.Done d -> K.done_attn d | _ -> false) ts
  | Error _ -> tail_done_attn payload

let more ts =
  match List.rev ts |> List.find_map (function K.Done d -> Some d | _ -> None) with
  | Some d -> K.done_more d
  | None -> false

(* ENVCHANGE 4/8/9/10/18 are client state, applied from every message that parses, a cancelled
   or drained reply included (2.2.1.7 lets the client discard data, not the session state). Re-applying the same
   ordered list is idempotent. *)
let apply_env s ts =
  List.iter
    (function
      | K.Env_change (K.Packet_size n) -> adopt_packet_size s n
      | K.Env_change (K.Begin_tx d) -> s.tx <- d
      | K.Env_change (K.Commit_tx _ | K.Rollback_tx _) -> s.tx <- 0L
      | K.Env_change K.Reset_ack ->
          (* the reset ended any open transaction server-side: the descriptor is gone with it *)
          s.reset_inflight <- false;
          s.tx <- 0L
      | _ -> ())
    ts

(* a request that carried RESETCONNECTION and was cancelled before ENVCHANGE 18 re-arms it *)
let after_cancel s =
  if s.reset_inflight then begin
    s.reset_inflight <- false;
    s.reset_pending <- true
  end

(* reads one whole response: messages until a final DONE without DONE_MORE, or, once an ATTENTION was sent, until
   DONE_ATTN (2.2.1.7: the client MUST read until the acknowledgement) *)
let read_response s =
  let budget = budget () in
  let acc = Buffer.create 4096 in
  let rec loop () =
    let _, payload = read_msg ~limit:(fun () -> s.packet_size) s budget in
    Buffer.add_string acc payload;
    let toks = K.tokens (Buffer.contents acc) in
    (match toks with
     | Ok ts -> apply_env s ts
     | Error _ -> ( match K.tokens payload with Ok ts -> apply_env s ts | Error _ -> ()));
    if attn_in payload toks then `Cancelled
    else if s.phase = Sent_attention then loop ()
    else
      match toks with
      | Error m -> fail (Protocol m)
      | Ok ts -> if more ts then loop () else `Tokens ts
  in
  loop ()

let with_reader s f =
  s.reader <- true;
  Fun.protect
    ~finally:(fun () ->
      s.reader <- false;
      Eio.Condition.broadcast s.cond)
    f

let decode_row cols vs =
  if List.length cols <> List.length vs then Error "row width differs from COLMETADATA"
  else
    List.fold_right2
      (fun (c : K.column) v acc ->
        match acc, Tds_values.decode c.typ v with
        | Ok l, Ok x -> Ok (x :: l)
        | (Error _ as e), _ -> e
        | _, Error m -> Error (Printf.sprintf "column %S: %s" c.name m))
      cols vs (Ok [])

(* 2.2.7.6 DONE_SRVERROR 0x100: "used in place of DONE_ERROR" for severe errors *)
let done_srverror (d : K.done_) = d.status land 0x100 <> 0

(* the request failed when an ERROR has class >= 11 (class 10 and below are informational, as
   SqlClient reads them), or when any DONE carries DONE_ERROR / DONE_SRVERROR; [Server] carries that ERROR *)
let build s ts =
  (* [per_set] gets one push per non-empty COLMETADATA, newest first, each with its own rows *)
  let cols = ref [] and rows = ref [] and msgs = ref [] and sets = ref 0 and bad_row = ref None and per_set = ref [] in
  List.iter
    (function
      | K.Col_metadata [] -> ()
      | K.Col_metadata cs ->
          cols := cs;
          incr sets;
          per_set := (cs, ref []) :: !per_set
      | K.Row vs | K.Nbc_row vs -> (
          match decode_row !cols vs with
          | Ok r -> (
              rows := r :: !rows;
              match !per_set with (_, rs) :: _ -> rs := r :: !rs | [] -> ())
          | Error m -> if !bad_row = None then bad_row := Some m)
      | K.Error m | K.Info m -> msgs := m :: !msgs
      | _ -> ())
    ts;
  let failed_done = List.exists (function K.Done d -> K.done_error d || done_srverror d | _ -> false) ts in
  let severe = List.find_map (function K.Error m when m.cls >= 11 -> Some m | _ -> None) ts in
  if s.reset_inflight then begin
    (* the server state is unknown, the session must not return to a pool *)
    s.reset_inflight <- false;
    kill s;
    Error (Protocol "reset not acknowledged")
  end
  else
    match severe, first_error ts, !bad_row with
    | Some m, _, _ -> Error (Server m)
    | None, Some m, _ when failed_done -> Error (Server m)
    | None, None, _ when failed_done -> Error (Protocol "DONE_ERROR / DONE_SRVERROR without an ERROR token")
    | _, _, Some m -> Error (Protocol m)
    | _ ->
        Ok { columns = !cols; rows = List.rev !rows; count = K.final_count ts; messages = List.rev !msgs; result_sets = !sets;
             sets = List.rev_map (fun (cs, rs) -> (cs, List.rev !rs)) !per_set }

(* 2.2.3.1.2: RESETCONNECTION only in the first packet of the request *)
let packets s ptype ~reset payload =
  match P.encode_message ptype ~status:0 ~packet_size:s.packet_size payload with
  | first :: rest when reset ->
      let b = Bytes.of_string first in
      Bytes.set_uint8 b 1 (Bytes.get_uint8 b 1 lor P.reset_bit);
      Bytes.to_string b :: rest
  | ps -> ps

let encode s = function
  | `Batch text -> ( try Ok (P.Sql_batch, Tds_batch.encode ~tx:s.tx text) with Failure m | Invalid_argument m -> Error m)
  | `Rpc (stmt, params) -> (
      match Tds_rpc.encode_execute_sql ~tx:s.tx ~stmt ~params with
      | Ok p -> Ok (P.Rpc, p)
      | Error m -> Error m
      | exception (Failure m | Invalid_argument m) -> Error m)

let execute s req =
  match s.phase with
  | Final -> Error (Transport "connection closed")
  | Sent_request | Sent_attention -> Error (Protocol "busy")
  | Logged_in -> (
      match encode s req with
      | Error m -> Error (Protocol m)
      | Ok (ptype, payload) -> (
          let reset = s.reset_pending in
          s.reset_pending <- false;
          s.reset_inflight <- reset;
          s.phase <- Sent_request;
          let run () =
            (* the reader slot covers the send too: a [cancel] from another fiber never reads while this fiber can *)
            let r =
              with_reader s (fun () ->
                  send s (packets s ptype ~reset payload);
                  let r = read_response s in
                  (* back to Logged In before the reader slot is released and [cancel] wakes *)
                  if r = `Cancelled then after_cancel s;
                  s.phase <- Logged_in;
                  r)
            in
            match r with `Cancelled -> Error (Protocol "cancelled") | `Tokens ts -> build s ts
          in
          match run () with
          | r -> r
          | exception (Eio.Cancel.Cancelled _ as e) ->
              (* the response stays unread (Sent_request): [cancel] drains it *)
              raise e
          | exception e -> (
              kill s;
              match classify e with Some err -> Error err | None -> raise e)))

let drain s budget =
  let rec loop () =
    let _, payload = read_msg ~limit:(fun () -> s.packet_size) s budget in
    let toks = K.tokens payload in
    (match toks with Ok ts -> apply_env s ts | Error _ -> ());
    if not (attn_in payload toks) then loop ()
  in
  loop ()

let cancel s =
  if s.phase = Sent_request then begin
    (* Sent Attention is entered before the ATTENTION send can yield, so a reply completing
       meanwhile is still read on to DONE_ATTN and a new [execute] is [busy], never handed the acknowledgement *)
    s.phase <- Sent_attention;
    Eio.Cancel.protect (fun () ->
        let run () =
          (* 2.2.1.7: an ATTENTION is a header-only packet with EOM *)
          send s (P.encode_message P.Attention ~status:0 ~packet_size:s.packet_size "");
          let budget = budget () in
          let rec wait () =
            if s.phase = Sent_attention then
              if s.reader then begin
                (* the executing fiber reads to DONE_ATTN; no yield between the test and the await *)
                Eio.Condition.await_no_mutex s.cond;
                wait ()
              end
              else
                with_reader s (fun () ->
                    drain s budget;
                    after_cancel s;
                    s.phase <- Logged_in)
          in
          wait ()
        in
        match s.timeout cancel_timeout_s run with
        | Some () -> ()
        | None -> kill s
        | exception _ -> kill s)
  end
