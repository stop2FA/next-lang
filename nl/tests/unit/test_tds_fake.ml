(* Tds_conn against the scripted fake server (Tds_fake) over a Unix.socketpair; no TCP, no database *)
module C = Nl_rt_tds.Tds_conn
module P = Nl_rt_tds.Tds_packet
module T = Nl_rt_tds.Tds_tls
module Ty = Nl_rt_tds.Tds_types
module F = Tds_fake

let login =
  {
    Nl_rt_tds.Tds_login7.hostname = "h";
    username = "u";
    password = "p";
    appname = "nl";
    servername = "s";
    database = "nl";
    packet_size = 4096;
    read_only_intent = false;
    client_lcid = 0x0409;
  }

let cfg ?(tls = T.Off) ?(timeout = 10.0) () =
  { C.tls; trust = T.Trust_any; login; packet_size = 4096; login_timeout_s = timeout }

let show_error = function
  | C.Transport m -> "Transport " ^ m
  | C.Server m -> Printf.sprintf "Server %ld %s" m.number m.text
  | C.Protocol m -> "Protocol " ^ m
  | C.Tls m -> "Tls " ^ m

let show_result = function Ok _ -> "Ok _" | Error e -> "Error (" ^ show_error e ^ ")"

let ok = function Ok r -> r | Error e -> failwith (show_error e)

(* connect over the socketpair, run [body], close; the fake thread is joined by F.run on every path *)
let connect_raw ?chunk ?(cfg = cfg ()) script body =
  F.run ?chunk script (fun fd ->
      Eio_main.run (fun env ->
          Eio.Switch.run (fun sw ->
              body env (C.connect ~sw ~net:(Eio.Stdenv.net env) ~clock:(Eio.Stdenv.clock env) (C.Fd fd) cfg))))

let with_conn ?chunk ?cfg script body =
  connect_raw ?chunk ?cfg script (fun env r ->
      let s = ok r in
      Fun.protect ~finally:(fun () -> C.close s) (fun () -> body env s))

let is ptype (m : F.msg) = m.ptype = ptype

let prelogin_enc (m : F.msg) =
  match Nl_rt_tds.Tds_prelogin.decode m.payload with Ok r -> Some r.encryption | Error _ -> None

(* PRELOGIN (client Off: ENCRYPT_NOT_SUP) answered NOT_SUP, LOGIN7 answered LOGINACK + ENVCHANGE db/packet size + DONE *)
let clear_login ?packet_size () =
  [
    F.Expect ("prelogin", fun m -> is P.Prelogin m && prelogin_enc m = Some `Not_sup);
    F.Reply (P.Reply, F.prelogin ~encryption:`Not_sup);
    F.Expect ("login7", is P.Login7);
    F.Reply (P.Reply, F.login_reply ?packet_size ());
  ]

let rows3 =
  F.colmetadata [ F.Int_col "id"; F.Nvarchar_col "name" ]
  ^ F.row [ F.int_val (Some 1); F.nvarchar_val (Some "a") ]
  ^ F.row [ F.int_val (Some 2); F.nvarchar_val None ]
  ^ F.row [ F.int_val (Some 3); F.nvarchar_val (Some "\xC3\xBC") ]
  ^ F.done_ ~count:3L ()

let rows3_expected = [ [ Some "1"; Some "a" ]; [ Some "2"; None ]; [ Some "3"; Some "\xC3\xBC" ] ]
let show_rows rs = String.concat "; " (List.map (fun r -> String.concat "," (List.map (Option.value ~default:"NULL") r)) rs)
let show_count = function None -> "None" | Some n -> Int64.to_string n
let rpc = `Rpc ("select id, name from t where id > @p1", [ ("@p1", (Ty.Int `I4 : Ty.sqltype), (Ty.Int 0L : Ty.value)) ])

let check_rows3 (r : C.reply) =
  Run.eq ~show:show_rows r.rows rows3_expected;
  Run.eq ~show:show_count r.count (Some 3L);
  Run.eq r.result_sets 1;
  Run.eq (List.map (fun (c : Nl_rt_tds.Tds_tokens.column) -> c.name) r.columns) [ "id"; "name" ]

let tls_login ~server ~mode =
  [
    F.Expect ("prelogin", is P.Prelogin);
    F.Reply (P.Reply, F.prelogin ~encryption:server);
    F.Tls_handshake mode;
    F.Expect ("login7 (decrypted)", is P.Login7);
    F.Reply (P.Reply, F.login_reply ());
  ]

let init () =
  Run.register "tds-fake: clear login, then a batch whose bare DONE has no count" (fun () ->
    with_conn
      (clear_login () @ [ F.Expect ("batch", is P.Sql_batch); F.Reply (P.Reply, F.done_ ()) ])
      (fun _ s ->
        let r = ok (C.execute s (`Batch "set nocount on")) in
        Run.eq ~show:show_count r.count None;
        Run.eq r.rows [];
        Run.eq r.result_sets 0;
        Run.eq (C.broken s) false));
  Run.register "tds-fake: rpc -> COLMETADATA/ROW/DONE(count 3), decoded texts" (fun () ->
    with_conn
      (clear_login () @ [ F.Expect ("rpc", is P.Rpc); F.Reply (P.Reply, rows3) ])
      (fun _ s -> check_rows3 (ok (C.execute s rpc))));
  Run.register "tds-fake: tls Required, full encryption, rpc through TLS records that straddle packets" (fun () ->
    with_conn ~cfg:(cfg ~tls:T.Required ())
      (F.Expect ("prelogin ON", fun m -> prelogin_enc m = Some `On)
       :: List.tl (tls_login ~server:`On ~mode:`Full)
      @ [ F.Expect ("rpc (decrypted)", is P.Rpc); F.Reply (P.Reply, rows3); F.Expect ("batch", is P.Sql_batch);
          F.Reply (P.Reply, F.done_ ~count:1L ()) ])
      (fun _ s ->
        check_rows3 (ok (C.execute s rpc));
        Run.eq ~show:show_count (ok (C.execute s (`Batch "update t set x = 1"))).count (Some 1L)));
  Run.register "tds-fake: tls Required, a request of three packets goes as one TLS record per packet" (fun () ->
    let big = `Rpc ("select id, name from t where id > @p1 /*" ^ String.make 5000 'x' ^ "*/", [ ("@p1", (Ty.Int `I4 : Ty.sqltype), (Ty.Int 0L : Ty.value)) ]) in
    with_conn ~cfg:(cfg ~tls:T.Required ())
      (F.Expect ("prelogin ON", fun m -> prelogin_enc m = Some `On)
       :: List.tl (tls_login ~server:`On ~mode:`Full)
      @ [ F.Records ("login", fun _ -> true);
          F.Expect ("rpc of three packets", fun m -> is P.Rpc m && List.length m.sizes = 3);
          F.Records ("one packet each", fun l -> List.length l = 3 && List.for_all (fun n -> n <= 4096) l);
          F.Reply (P.Reply, rows3) ])
      (fun _ s -> check_rows3 (ok (C.execute s big))));
  Run.register "tds-fake: client Login_only + server REQ switches to full encryption" (fun () ->
    with_conn ~cfg:(cfg ~tls:T.Login_only ())
      (F.Expect ("prelogin OFF", fun m -> prelogin_enc m = Some `Off)
       :: List.tl (tls_login ~server:`Req ~mode:`Full)
      @ [ F.Expect ("rpc (decrypted)", is P.Rpc); F.Reply (P.Reply, rows3) ])
      (fun _ s -> check_rows3 (ok (C.execute s rpc))));
  Run.register "tds-fake: client Login_only + server ON switches to full encryption" (fun () ->
    with_conn ~cfg:(cfg ~tls:T.Login_only ())
      (F.Expect ("prelogin OFF", fun m -> prelogin_enc m = Some `Off)
       :: List.tl (tls_login ~server:`On ~mode:`Full)
      @ [ F.Expect ("rpc (decrypted)", is P.Rpc); F.Reply (P.Reply, rows3) ])
      (fun _ s -> check_rows3 (ok (C.execute s rpc))));
  Run.register "tds-fake: client Off (NOT_SUP) + server REQ is a Tls error, no handshake" (fun () ->
    connect_raw
      [ F.Expect ("prelogin NOT_SUP", fun m -> prelogin_enc m = Some `Not_sup); F.Reply (P.Reply, F.prelogin ~encryption:`Req);
        F.Wait_eof ]
      (fun _ r -> Run.eq ~show:show_result r (Error (C.Tls "server requires encryption; use Required"))));
  Run.register "tds-fake: Login_only + server OFF encrypts LOGIN7 only, the reply and later requests are clear" (fun () ->
    with_conn ~cfg:(cfg ~tls:T.Login_only ())
      (tls_login ~server:`Off ~mode:`Login_only
      @ [ F.Expect ("clear batch", is P.Sql_batch); F.Reply (P.Reply, F.done_ ~count:2L ()) ])
      (fun _ s -> Run.eq ~show:show_count (ok (C.execute s (`Batch "delete from t"))).count (Some 2L)));
  Run.register "tds-fake: ERROR 2627 + DONE_ERROR is Server" (fun () ->
    with_conn
      (clear_login ()
      @ [ F.Expect ("rpc", is P.Rpc);
          F.Reply (P.Reply, F.error ~number:2627 ~text:"Violation of PRIMARY KEY constraint" () ^ F.done_ ~status:F.done_error ());
          F.Expect ("next", is P.Sql_batch); F.Reply (P.Reply, F.info ~number:5701 ~text:"ctx" ^ F.done_ ()) ])
      (fun _ s ->
        (match C.execute s rpc with
         | Error (C.Server m) -> Run.eq m.number 2627l
         | r -> failwith ("expected Server, got " ^ show_result r));
        Run.eq (C.broken s) false;
        let r = ok (C.execute s (`Batch "select 1")) in
        Run.eq (List.map (fun (m : Nl_rt_tds.Tds_tokens.msg) -> m.number) r.messages) [ 5701l ]));
  Run.register "tds-fake: two result sets in one reply" (fun () ->
    let two =
      F.colmetadata [ F.Int_col "a" ] ^ F.row [ F.int_val (Some 1) ] ^ F.done_ ~status:F.done_more ~count:1L ()
      ^ F.colmetadata [ F.Int_col "b" ] ^ F.row [ F.int_val (Some 2) ] ^ F.done_ ~count:1L ()
    in
    with_conn
      (clear_login () @ [ F.Expect ("batch", is P.Sql_batch); F.Reply (P.Reply, two) ])
      (fun _ s ->
        let r = ok (C.execute s (`Batch "select 1 a; select 2 b")) in
        Run.eq r.result_sets 2;
        Run.eq ~show:show_rows r.rows [ [ Some "1" ]; [ Some "2" ] ]));
  (* [sets] keeps each non-empty COLMETADATA with its own rows, in arrival
     order; [columns], [rows] and [result_sets] keep their meaning *)
  let names cs = List.map (fun (c : Nl_rt_tds.Tds_tokens.column) -> c.name) cs in
  let named sets = List.map (fun (cs, rs) -> (names cs, rs)) sets in
  let show_sets l = String.concat " | " (List.map (fun (ns, rs) -> String.concat "," ns ^ ": " ^ show_rows rs) l) in
  let one_reply reply check =
    with_conn (clear_login () @ [ F.Expect ("rpc", is P.Rpc); F.Reply (P.Reply, reply) ]) (fun _ s -> check (ok (C.execute s rpc)))
  in
  Run.register "tds-fake: sets: two COLMETADATA of different shapes, rows paired with their own columns" (fun () ->
    one_reply
      (F.colmetadata [ F.Int_col "a" ] ^ F.row [ F.int_val (Some 1) ] ^ F.row [ F.int_val (Some 2) ] ^ F.done_ ~token:'\xFF' ~count:2L ()
      ^ F.colmetadata [ F.Nvarchar_col "error"; F.Int_col "b" ] ^ F.row [ F.nvarchar_val (Some "x"); F.int_val None ]
      ^ F.done_ ~token:'\xFF' ~count:1L () ^ F.done_ ~token:'\xFE' ())
      (fun r ->
        Run.eq ~show:show_sets (named r.sets) [ ([ "a" ], [ [ Some "1" ]; [ Some "2" ] ]); ([ "error"; "b" ], [ [ Some "x"; None ] ]) ];
        Run.eq r.result_sets 2;
        Run.eq ~show:show_rows r.rows [ [ Some "1" ]; [ Some "2" ]; [ Some "x"; None ] ];
        Run.eq (names r.columns) [ "error"; "b" ];
        Run.eq ~show:show_count r.count (Some 1L)));
  Run.register "tds-fake: sets: an if/else whose second arm runs is one set" (fun () ->
    one_reply
      (F.done_ ~token:'\xFF' () ^ F.colmetadata [ F.Int_col "id"; F.Nvarchar_col "name" ] ^ F.row [ F.int_val (Some 7); F.nvarchar_val (Some "n") ]
      ^ F.done_ ~token:'\xFF' ~count:1L () ^ F.done_ ~token:'\xFE' ())
      (fun r ->
        Run.eq ~show:show_sets (named r.sets) [ ([ "id"; "name" ], [ [ Some "7"; Some "n" ] ]) ];
        Run.eq r.result_sets 1));
  Run.register "tds-fake: sets: a zero-row first set, then rows; DONEINPROC counts" (fun () ->
    one_reply
      (F.colmetadata [ F.Int_col "a" ] ^ F.done_ ~token:'\xFF' ~count:0L () ^ F.colmetadata [ F.Int_col "b" ] ^ F.row [ F.int_val (Some 3) ]
      ^ F.row [ F.int_val (Some 4) ] ^ F.done_ ~token:'\xFF' ~count:2L () ^ F.done_ ~token:'\xFE' ())
      (fun r ->
        Run.eq ~show:show_sets (named r.sets) [ ([ "a" ], []); ([ "b" ], [ [ Some "3" ]; [ Some "4" ] ]) ];
        Run.eq r.result_sets 2;
        Run.eq ~show:show_count r.count (Some 2L)));
  Run.register "tds-fake: sets: no COLMETADATA is no set; a one-set reply's set is its columns and rows" (fun () ->
    one_reply (F.done_ ~count:0L ()) (fun r -> Run.eq (named r.sets) []; Run.eq r.result_sets 0);
    one_reply rows3 (fun r ->
        check_rows3 r;
        Run.eq ~show:show_sets (named r.sets) [ (names r.columns, r.rows) ]));
  (* NBCROW rows land in their own set; a class >= 11 ERROR after the first set fails the
     whole reply (no partial rows reach the caller); a NoMetaData COLMETADATA (0xFFFF) mid-reply opens no set *)
  Run.register "tds-fake: sets: NBCROW rows are paired with their own set's columns" (fun () ->
    one_reply
      (F.colmetadata [ F.Int_col "a" ] ^ F.row [ F.int_val (Some 1) ] ^ F.done_ ~token:'\xFF' ~count:1L ()
      ^ F.colmetadata [ F.Nvarchar_col "e"; F.Int_col "b"; F.Int_col "c" ]
      ^ F.nbc_row [ None; Some (F.int_val (Some 5)); None ]
      ^ F.nbc_row [ Some (F.nvarchar_val (Some "y")); None; Some (F.int_val (Some 6)) ]
      ^ F.done_ ~token:'\xFF' ~count:2L () ^ F.done_ ~token:'\xFE' ())
      (fun r ->
        Run.eq ~show:show_sets (named r.sets)
          [ ([ "a" ], [ [ Some "1" ] ]); ([ "e"; "b"; "c" ], [ [ None; Some "5"; None ]; [ Some "y"; None; Some "6" ] ]) ];
        Run.eq r.result_sets 2));
  Run.register "tds-fake: sets: a class 16 ERROR after the first set is Server, no partial rows" (fun () ->
    with_conn
      (clear_login ()
      @ [ F.Expect ("rpc", is P.Rpc);
          F.Reply
            ( P.Reply,
              F.colmetadata [ F.Int_col "a" ] ^ F.row [ F.int_val (Some 1) ] ^ F.done_ ~token:'\xFF' ~count:1L ()
              ^ F.error ~cls:16 ~number:245 ~text:"Conversion failed" ()
              ^ F.done_ ~token:'\xFF' ~status:F.done_error () ^ F.done_ ~token:'\xFE' ~status:F.done_error () );
          F.Expect ("next", is P.Sql_batch); F.Reply (P.Reply, F.done_ ()) ])
      (fun _ s ->
        (match C.execute s rpc with
         | Error (C.Server m) -> Run.eq m.number 245l
         | r -> failwith ("expected Server, got " ^ show_result r));
        Run.eq (C.broken s) false;
        Run.eq (ok (C.execute s (`Batch "select 1"))).rows []));
  Run.register "tds-fake: sets: a NoMetaData COLMETADATA (0xFFFF) mid-reply opens no set" (fun () ->
    one_reply
      (F.colmetadata [ F.Int_col "a" ] ^ F.row [ F.int_val (Some 1) ] ^ F.done_ ~token:'\xFF' ~count:1L ()
      ^ F.no_metadata ^ F.done_ ~token:'\xFF' ~count:0L ()
      ^ F.colmetadata [ F.Int_col "b" ] ^ F.row [ F.int_val (Some 2) ] ^ F.done_ ~token:'\xFF' ~count:1L ()
      ^ F.done_ ~token:'\xFE' ())
      (fun r ->
        Run.eq ~show:show_sets (named r.sets) [ ([ "a" ], [ [ Some "1" ] ]); ([ "b" ], [ [ Some "2" ] ]) ];
        Run.eq r.result_sets 2;
        Run.eq ~show:show_rows r.rows [ [ Some "1" ]; [ Some "2" ] ]));
  Run.register "tds-fake: a DONE_MORE message is followed by the next message in one execute" (fun () ->
    with_conn
      (clear_login ()
      @ [ F.Expect ("batch", is P.Sql_batch);
          F.Reply (P.Reply, F.colmetadata [ F.Int_col "a" ] ^ F.row [ F.int_val (Some 7) ] ^ F.done_ ~status:F.done_more ());
          F.Reply (P.Reply, F.done_ ~count:1L ()); F.Expect ("next", is P.Sql_batch); F.Reply (P.Reply, F.done_ ()) ])
      (fun _ s ->
        let r = ok (C.execute s (`Batch "select 7")) in
        Run.eq ~show:show_rows r.rows [ [ Some "7" ] ];
        Run.eq ~show:show_count r.count (Some 1L);
        Run.eq ~show:show_count (ok (C.execute s (`Batch "x"))).count None));
  Run.register "tds-fake: execute while busy, cancel mid-reply, DONE_ATTN consumed, next request succeeds" (fun () ->
    with_conn
      (clear_login ()
      @ [ F.Expect ("slow batch", is P.Sql_batch);
          F.Reply (P.Reply, F.colmetadata [ F.Int_col "a" ] ^ F.row [ F.int_val (Some 1) ] ^ F.done_ ~status:F.done_more ());
          F.Delay_until_attention; F.Reply (P.Reply, F.done_ ~status:F.done_attn ());
          F.Expect ("next", is P.Sql_batch); F.Reply (P.Reply, F.done_ ~count:4L ()) ])
      (fun _ s ->
        let first = ref None in
        Eio.Fiber.both
          (fun () -> first := Some (C.execute s (`Batch "waitfor delay '01:00'")))
          (fun () ->
            Run.eq ~show:show_result (C.execute s (`Batch "select 1")) (Error (C.Protocol "busy"));
            C.cancel s);
        Run.eq ~show:show_result (Option.get !first) (Error (C.Protocol "cancelled"));
        Run.eq (C.broken s) false;
        Run.eq ~show:show_count (ok (C.execute s (`Batch "select 1"))).count (Some 4L)));
  Run.register "tds-fake: cancel after the executing fiber was cancelled drains the reply itself" (fun () ->
    with_conn
      (clear_login ()
      @ [ F.Expect ("slow batch", is P.Sql_batch); F.Delay_until_attention;
          F.Reply (P.Reply, F.done_ ~status:F.done_attn ()); F.Expect ("next", is P.Sql_batch);
          F.Reply (P.Reply, F.done_ ~count:5L ()) ])
      (fun env s ->
        (match Eio.Time.with_timeout (Eio.Stdenv.clock env) 0.2 (fun () -> Ok (C.execute s (`Batch "slow"))) with
         | Error `Timeout -> ()
         | Ok r -> failwith ("expected a timeout, got " ^ show_result r));
        Run.eq ~show:show_result (C.execute s (`Batch "x")) (Error (C.Protocol "busy"));
        C.cancel s;
        Run.eq (C.broken s) false;
        Run.eq ~show:show_count (ok (C.execute s (`Batch "select 1"))).count (Some 5L)));
  Run.register "tds-fake: cancel with nothing in flight is a no-op" (fun () ->
    with_conn
      (clear_login () @ [ F.Expect ("batch", is P.Sql_batch); F.Reply (P.Reply, F.done_ ()) ])
      (fun _ s ->
        C.cancel s;
        ignore (ok (C.execute s (`Batch "select 1")))));
  Run.register "tds-fake: reset sets RESETCONNECTION on the first packet only, ENVCHANGE 18 answers" (fun () ->
    let first_only (m : F.msg) =
      List.length m.statuses > 1
      && List.mapi (fun i st -> (i = 0) = (st land P.reset_bit <> 0)) m.statuses |> List.for_all Fun.id
    in
    with_conn
      (clear_login ~packet_size:512 ()
      @ [ F.Expect ("reset batch", first_only); F.Reply (P.Reply, F.envchange_reset_ack ^ F.done_ ());
          F.Expect ("no reset bit", fun m -> m.status land P.reset_bit = 0); F.Reply (P.Reply, F.done_ ()) ])
      (fun _ s ->
        C.reset s;
        ignore (ok (C.execute s (`Batch (String.make 600 'x'))));
        ignore (ok (C.execute s (`Batch "select 1")))));
  Run.register "tds-fake: a reset the server does not acknowledge is Protocol" (fun () ->
    with_conn
      (clear_login () @ [ F.Expect ("reset bit", fun m -> m.status land P.reset_bit <> 0); F.Reply (P.Reply, F.done_ ()) ])
      (fun _ s ->
        C.reset s;
        Run.eq ~show:show_result (C.execute s (`Batch "select 1")) (Error (C.Protocol "reset not acknowledged"));
        Run.eq (C.broken s) true));
  Run.register "tds-fake: ENVCHANGE 8 descriptor is sent in the next request's ALL_HEADERS" (fun () ->
    let d = 0x0102030405060708L in
    with_conn
      (clear_login ()
      @ [ F.Expect ("begin", is P.Sql_batch); F.Reply (P.Reply, F.envchange_begin_tx d ^ F.done_ ());
          F.Expect ("descriptor", fun m -> String.sub m.payload 10 8 = F.u64 d); F.Reply (P.Reply, F.done_ ()) ])
      (fun _ s ->
        ignore (ok (C.execute s (`Batch "begin tran")));
        ignore (ok (C.execute s (`Batch "insert t values (1)")))));
  Run.register "tds-fake: ENVCHANGE 18 (reset ack) zeroes the transaction descriptor" (fun () ->
    let d = 0x0102030405060708L in
    with_conn
      (clear_login ()
      @ [ F.Expect ("begin", is P.Sql_batch); F.Reply (P.Reply, F.envchange_begin_tx d ^ F.done_ ());
          F.Expect ("reset, descriptor still sent", fun m -> m.status land P.reset_bit <> 0 && String.sub m.payload 10 8 = F.u64 d);
          F.Reply (P.Reply, F.envchange_reset_ack ^ F.done_ ());
          F.Expect ("descriptor zero", fun m -> String.sub m.payload 10 8 = F.u64 0L); F.Reply (P.Reply, F.done_ ()) ])
      (fun _ s ->
        ignore (ok (C.execute s (`Batch "begin tran")));
        C.reset s;
        ignore (ok (C.execute s (`Batch "select 1")));
        ignore (ok (C.execute s (`Batch "select 2")))));
  Run.register "tds-fake: socket dropped mid-reply is Transport and broken" (fun () ->
    (* a Reply packet header announcing 100 payload bytes, 20 sent, then the server closes *)
    let partial = "\x04\x00\x00\x6C\x00\x00\x01\x00" ^ String.make 20 '\x00' in
    with_conn
      (clear_login () @ [ F.Expect ("batch", is P.Sql_batch); F.Raw partial; F.Close ])
      (fun _ s ->
        (match C.execute s (`Batch "select 1") with
         | Error (C.Transport _) -> ()
         | r -> failwith ("expected Transport, got " ^ show_result r));
        Run.eq (C.broken s) true;
        Run.eq ~show:show_result (C.execute s (`Batch "select 1")) (Error (C.Transport "connection closed"))));
  Run.register "tds-fake: ENVCHANGE 4 packet size 512 is honoured on the next request" (fun () ->
    with_conn
      (clear_login ~packet_size:512 ()
      @ [ F.Expect ("<= 512-byte packets", fun m -> List.length m.sizes > 1 && List.for_all (fun n -> n <= 512) m.sizes);
          F.Reply (P.Reply, F.done_ ()) ])
      (fun _ s -> ignore (ok (C.execute s (`Batch (String.make 1000 'y'))))));
  Run.register "tds-fake: ENVCHANGE 4 packet size 100 fails the login with Protocol" (fun () ->
    connect_raw (clear_login ~packet_size:100 () @ [ F.Wait_eof ]) (fun _ r ->
        match r with
        | Error (C.Protocol m) -> Run.contains m "100"
        | r -> failwith ("expected Protocol, got " ^ show_result r)));
  Run.register "tds-fake: login timeout when PRELOGIN is never answered" (fun () ->
    connect_raw ~cfg:(cfg ~timeout:0.2 ()) [ F.Expect ("prelogin", is P.Prelogin); F.Wait_eof ] (fun _ r ->
        Run.eq ~show:show_result r (Error (C.Transport "login timeout"))));
  Run.register "tds-fake: a login ERROR is Server" (fun () ->
    connect_raw
      [ F.Expect ("prelogin", is P.Prelogin); F.Reply (P.Reply, F.prelogin ~encryption:`Not_sup);
        F.Expect ("login7", is P.Login7);
        F.Reply (P.Reply, F.error ~number:18456 ~text:"Login failed" () ^ F.done_ ~status:F.done_error ()); F.Wait_eof ]
      (fun _ r ->
        match r with Error (C.Server m) -> Run.eq m.number 18456l | r -> failwith ("expected Server, got " ^ show_result r)));
  Run.register "tds-fake: Strict mode is not supported (Tls error, nothing sent)" (fun () ->
    connect_raw ~cfg:(cfg ~tls:T.Strict ()) [ F.Wait_eof ] (fun _ r ->
        Run.eq ~show:show_result r (Error (C.Tls "strict mode (TDS 8) is not supported"))));
  Run.register "tds-fake: client Required, server NOT_SUP is a Tls error" (fun () ->
    connect_raw ~cfg:(cfg ~tls:T.Required ())
      [ F.Expect ("prelogin", is P.Prelogin); F.Reply (P.Reply, F.prelogin ~encryption:`Not_sup); F.Wait_eof ]
      (fun _ r -> match r with Error (C.Tls _) -> () | r -> failwith ("expected Tls, got " ^ show_result r)));
  Run.register "tds-fake: client Login_only, server NOT_SUP is a Tls error, LOGIN7 never sent in clear" (fun () ->
    connect_raw ~cfg:(cfg ~tls:T.Login_only ())
      [ F.Expect ("prelogin OFF", fun m -> is P.Prelogin m && prelogin_enc m = Some `Off);
        F.Reply (P.Reply, F.prelogin ~encryption:`Not_sup); F.Wait_eof ]
      (fun _ r ->
        Run.eq ~show:show_result r (Error (C.Tls "server refused encryption; use Off for a clear-text login"))));
  Run.register "tds-fake: more than 65536 packets in one response is Protocol \"message too long\"" (fun () ->
    let hdr = "\x04\x00\x00\x08\x00\x00\x01\x00" in
    with_conn
      (clear_login () @ [ F.Expect ("batch", is P.Sql_batch); F.Raw (String.concat "" (List.init 65537 (fun _ -> hdr))); F.Wait_eof ])
      (fun _ s ->
        Run.eq ~show:show_result (C.execute s (`Batch "select 1")) (Error (C.Protocol "message too long"));
        Run.eq (C.broken s) true))

(* helpers for the cancel and reset tests *)
let cancel_from_other_fiber s req =
  let first = ref None in
  Eio.Fiber.both (fun () -> first := Some (C.execute s req)) (fun () -> C.cancel s);
  Option.get !first

let server_number = function Error (C.Server m) -> Some m.number | _ -> None
let tx_d = 0x1122334455667788L

let bit (m : F.msg) = m.status land P.reset_bit <> 0

let begin_tran_cancelled ?(reset = false) ~drain () =
  let first = F.envchange_begin_tx tx_d ^ F.colmetadata [ F.Int_col "a" ] ^ F.row [ F.int_val (Some 1) ] ^ F.done_ ~status:F.done_more () in
  let mid = if drain then [ F.Delay_until_attention; F.Reply (P.Reply, first) ] else [ F.Reply (P.Reply, first); F.Delay_until_attention ] in
  with_conn
    (clear_login ()
    @ [ F.Expect ("begin tran", fun m -> is P.Sql_batch m && bit m = reset) ] @ mid
    @ [ F.Reply (P.Reply, F.done_ ~status:F.done_attn ());
        (* with [reset]: no ENVCHANGE 18 came before the cancel, so the next request carries the bit again *)
        F.Expect ("descriptor kept", fun m -> String.sub m.payload 10 8 = F.u64 tx_d && bit m = reset);
        F.Reply (P.Reply, (if reset then F.envchange_reset_ack else "") ^ F.done_ ()) ])
    (fun env s ->
      if reset then C.reset s;
      if drain then begin
        (match Eio.Time.with_timeout (Eio.Stdenv.clock env) 0.2 (fun () -> Ok (C.execute s (`Batch "begin tran; waitfor"))) with
         | Error `Timeout -> ()
         | Ok r -> failwith ("expected a timeout, got " ^ show_result r));
        C.cancel s
      end
      else Run.eq ~show:show_result (cancel_from_other_fiber s (`Batch "begin tran; waitfor")) (Error (C.Protocol "cancelled"));
      ignore (ok (C.execute s (`Batch "insert t values (1)"))))

let plain_reply payload = String.concat "" (P.encode_message P.Reply ~status:0 ~packet_size:4096 payload)

(* protocol guards: TLS framing, RNG seeding, packet type and size, routing at login, broken after close,
   and the reset re-armed after a cancel *)
let protocol_guard_tests () =
  Run.register "tds-fake: clear-text bytes after the last handshake flight are a Tls error" (fun () ->
    (* a genuine handshake, then a forged LOGINACK and forged rows in the same write *)
    let forged =
      plain_reply (F.login_reply ())
      ^ plain_reply (F.colmetadata [ F.Int_col "forged" ] ^ F.row [ F.int_val (Some 666) ] ^ F.done_ ~count:1L ())
    in
    connect_raw ~cfg:(cfg ~tls:T.Required ())
      [ F.Expect ("prelogin ON", fun m -> prelogin_enc m = Some `On); F.Reply (P.Reply, F.prelogin ~encryption:`On);
        F.Tls_handshake_inject forged; F.Wait_eof ]
      (fun _ r -> Run.eq ~show:show_result r (Error (C.Tls "unexpected plaintext after the TLS handshake"))));
  Run.register "tds-fake: Required, several TDS packets in one TLS record are all read (positive control)" (fun () ->
    let split p = String.concat "" (P.encode_message P.Reply ~status:0 ~packet_size:64 p) in
    with_conn ~chunk:16384 ~cfg:(cfg ~tls:T.Required ())
      [ F.Expect ("prelogin ON", fun m -> prelogin_enc m = Some `On); F.Reply (P.Reply, F.prelogin ~encryption:`On);
        F.Tls_handshake `Full; F.Expect ("login7 (decrypted)", is P.Login7); F.Raw (split (F.login_reply ()));
        F.Expect ("rpc (decrypted)", is P.Rpc); F.Raw (split rows3) ]
      (fun _ s -> check_rows3 (ok (C.execute s rpc))));
  Run.register "tds-fake: connect seeds the RNG when no generator is installed" (fun () ->
    let script = (F.Expect ("prelogin ON", fun m -> prelogin_enc m = Some `On) :: List.tl (tls_login ~server:`On ~mode:`Full)) in
    F.run script (fun fd ->
        (* the fake server is blocked on the PRELOGIN read: it needs the RNG only after the client hello *)
        Mirage_crypto_rng.unset_default_generator ();
        Eio_main.run (fun env ->
            Eio.Switch.run (fun sw ->
                let s = ok (C.connect ~sw ~net:(Eio.Stdenv.net env) ~clock:(Eio.Stdenv.clock env) (C.Fd fd) (cfg ~tls:T.Required ())) in
                C.close s))));
  Run.register "tds-fake: a reply packet of type 0x12 after login is Protocol" (fun () ->
    with_conn
      (clear_login ()
      @ [ F.Expect ("batch", is P.Sql_batch); F.Raw (String.concat "" (P.encode_message P.Prelogin ~status:0 ~packet_size:4096 (F.done_ ()))) ])
      (fun _ s ->
        Run.eq ~show:show_result (C.execute s (`Batch "select 1")) (Error (C.Protocol "unexpected packet type 0x12"));
        Run.eq (C.broken s) true));
  Run.register "tds-fake: a 5000-byte packet after negotiating 4096 is Protocol" (fun () ->
    let big = "\x04\x01\x13\x88\x00\x00\x01\x00" ^ String.make 4992 '\x00' in
    with_conn
      (clear_login () @ [ F.Expect ("batch", is P.Sql_batch); F.Raw big; F.Wait_eof ])
      (fun _ s ->
        Run.eq ~show:show_result (C.execute s (`Batch "select 1"))
          (Error (C.Protocol "packet length 5000 exceeds the packet size 4096"));
        Run.eq (C.broken s) true));
  Run.register "tds-fake: ENVCHANGE 20 (routing) at login is Protocol" (fun () ->
    connect_raw
      [ F.Expect ("prelogin", is P.Prelogin); F.Reply (P.Reply, F.prelogin ~encryption:`Not_sup);
        F.Expect ("login7", is P.Login7); F.Reply (P.Reply, F.envchange 20 "\x00\x00" "\x00\x00" ^ F.login_reply ()); F.Wait_eof ]
      (fun _ r -> Run.eq ~show:show_result r (Error (C.Protocol "routing is not supported"))));
  Run.register "tds-fake: broken is true after close" (fun () ->
    with_conn (clear_login () @ [ F.Wait_eof ]) (fun _ s ->
        Run.eq (C.broken s) false;
        C.close s;
        Run.eq (C.broken s) true));
  Run.register "tds-fake: a reset request drained by cancel re-arms the reset" (fun () ->
    begin_tran_cancelled ~reset:true ~drain:true ())

let init () =
  init ();
  protocol_guard_tests ();
  Run.register "tds-fake: a reply completing as ATTENTION arrives is read on to DONE_ATTN, the next request gets its own" (fun () ->
    with_conn
      (clear_login ()
      @ [ F.Expect ("batch", is P.Sql_batch); F.Delay_until_attention;
          F.Reply (P.Reply, F.colmetadata [ F.Int_col "a" ] ^ F.row [ F.int_val (Some 1) ] ^ F.done_ ~count:1L ());
          F.Reply (P.Reply, F.done_ ~status:F.done_attn ()); F.Expect ("next", is P.Sql_batch);
          F.Reply (P.Reply, F.done_ ~count:9L ()) ])
      (fun _ s ->
        Run.eq ~show:show_result (cancel_from_other_fiber s (`Batch "select 1")) (Error (C.Protocol "cancelled"));
        Run.eq ~show:show_count (ok (C.execute s (`Batch "select 2"))).count (Some 9L)));
  Run.register "tds-fake: ERROR class 16 with a plain DONE is Server" (fun () ->
    with_conn
      (clear_login () @ [ F.Expect ("batch", is P.Sql_batch); F.Reply (P.Reply, F.error ~cls:16 ~number:50000 ~text:"raised" () ^ F.done_ ()) ])
      (fun _ s -> Run.eq (server_number (C.execute s (`Batch "raiserror('raised', 16, 1)"))) (Some 50000l)));
  Run.register "tds-fake: ERROR class 10 with a plain DONE is Ok, listed in messages" (fun () ->
    with_conn
      (clear_login () @ [ F.Expect ("batch", is P.Sql_batch); F.Reply (P.Reply, F.error ~cls:10 ~number:50001 ~text:"note" () ^ F.done_ ()) ])
      (fun _ s ->
        let r = ok (C.execute s (`Batch "raiserror('note', 10, 1)")) in
        Run.eq (List.map (fun (m : Nl_rt_tds.Tds_tokens.msg) -> (m.number, m.cls)) r.messages) [ (50001l, 10) ]));
  Run.register "tds-fake: DONE_SRVERROR is an error, with or without an ERROR token" (fun () ->
    with_conn
      (clear_login ()
      @ [ F.Expect ("batch", is P.Sql_batch);
          F.Reply (P.Reply, F.error ~cls:10 ~number:50002 ~text:"severe" () ^ F.done_ ~status:F.done_srverror ());
          F.Expect ("bare", is P.Sql_batch); F.Reply (P.Reply, F.done_ ~status:F.done_srverror ());
          F.Expect ("after", is P.Sql_batch); F.Reply (P.Reply, F.done_ ()) ])
      (fun _ s ->
        Run.eq (server_number (C.execute s (`Batch "a"))) (Some 50002l);
        (match C.execute s (`Batch "b") with
         | Error (C.Protocol m) -> Run.contains m "DONE_SRVERROR"
         | r -> failwith ("expected Protocol, got " ^ show_result r));
        Run.eq (C.broken s) false;
        ignore (ok (C.execute s (`Batch "c")))));
  Run.register "tds-fake: a cancelled request that carried RESETCONNECTION re-arms the reset" (fun () ->
    let bit (m : F.msg) = m.status land P.reset_bit <> 0 in
    with_conn
      (clear_login ()
      @ [ F.Expect ("reset bit", bit); F.Delay_until_attention; F.Reply (P.Reply, F.done_ ~status:F.done_attn ());
          F.Expect ("reset bit again", bit); F.Reply (P.Reply, F.envchange_reset_ack ^ F.done_ ());
          F.Expect ("no reset bit", fun m -> not (bit m)); F.Reply (P.Reply, F.done_ ()) ])
      (fun _ s ->
        C.reset s;
        Run.eq ~show:show_result (cancel_from_other_fiber s (`Batch "slow")) (Error (C.Protocol "cancelled"));
        ignore (ok (C.execute s (`Batch "select 1")));
        ignore (ok (C.execute s (`Batch "select 2")))));
  Run.register "tds-fake: ENVCHANGE 8 in a reply cancelled by the reading fiber is kept" (fun () ->
    begin_tran_cancelled ~drain:false ());
  Run.register "tds-fake: ENVCHANGE 8 in a reply drained by cancel is kept" (fun () -> begin_tran_cancelled ~drain:true ())
