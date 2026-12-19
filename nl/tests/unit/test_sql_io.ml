(* the owned pgx Io over a Unix.socketpair with an in-process fake server; no TCP, no
   database, no PG* variable read or set *)
module Q = Nl_rt_sql
module S = Nl_rt.Sql

(* what the fake server answers to an Execute *)
type reply = Tag of string | Error_42p01 | No_tag | Drop_commit

(* per-text rows and one-shot faults. [rows] maps a Parse text to its columns and DataRows
   (a [None] cell is a NULL); a Describe of such a statement is answered [t] then [T], an Execute [D]* then
   [C SELECT n]. [fail_bind] answers the next Bind with a 26000 ErrorResponse; [drop_exec] closes the socket at the
   next Execute. The messages are synthetic, built from the Postgres v3 protocol (every column OID 25 text, a NULL
   cell length -1), not captured from a server *)
type ctl = { rows : (string * (string list * string option list list)) list; fail_bind : bool Atomic.t; drop_exec : bool Atomic.t }

let no_ctl () = { rows = []; fail_bind = Atomic.make false; drop_exec = Atomic.make false }

let texts = ref []

(* the C string at [pos] of a message body and the position after its NUL *)
let cstr body pos =
  let e = String.index_from body pos '\000' in
  (String.sub body pos (e - pos), e + 1)

let row_description cols =
  let b = Buffer.create 64 in
  Buffer.add_int16_be b (List.length cols);
  List.iter
    (fun c ->
      Buffer.add_string b c;
      Buffer.add_char b '\000';
      Buffer.add_int32_be b 0l (* table OID *);
      Buffer.add_int16_be b 0 (* column number *);
      Buffer.add_int32_be b 25l (* type OID: text *);
      Buffer.add_int16_be b (-1) (* type size: varlena *);
      Buffer.add_int32_be b (-1l) (* type modifier *);
      Buffer.add_int16_be b 0 (* format: text *))
    cols;
  Buffer.contents b

let data_row cells =
  let b = Buffer.create 64 in
  Buffer.add_int16_be b (List.length cells);
  List.iter
    (function
      | None -> Buffer.add_int32_be b (-1l)
      | Some v ->
          Buffer.add_int32_be b (Int32.of_int (String.length v));
          Buffer.add_string b v)
    cells;
  Buffer.contents b

(* the StartupMessage bodies the fakes read, newest first *)
let startups = ref []

let serve ?(ctl = no_ctl ()) ?auth reply seen fd =
  let ic = Unix.in_channel_of_descr fd and oc = Unix.out_channel_of_descr fd in
  let send t payload =
    output_char oc t;
    output_binary_int oc (String.length payload + 4);
    output_string oc payload
  in
  (* [auth] is the server side of the authentication exchange (synthetic, from the protocol
     spec), handed the channel and a flushing [send]; without it the fake answers trust: R 0 then Z *)
  let startup () =
    let n = input_binary_int ic in
    startups := really_input_string ic (n - 4) :: !startups;
    (match auth with
     | None ->
         send 'R' "\000\000\000\000";
         send 'Z' "I"
     | Some a -> a ic (fun t p -> send t p; flush oc));
    flush oc
  in
  let failed = ref false in
  (* statement name to its Parse text, and the text of the last Bind *)
  let stmts = Hashtbl.create 4 and bound = ref "" in
  let rows_of text = List.assoc_opt text ctl.rows in
  let rec loop () =
    let t = input_char ic in
    let body = really_input_string ic (input_binary_int ic - 4) in
    seen := t :: !seen;
    (match t with
     | 'Q' ->
         let text = String.sub body 0 (String.length body - 1) in
         texts := text :: !texts;
         let verb = String.uppercase_ascii (List.hd (String.split_on_char ' ' text)) in
         if verb = "COMMIT" && reply = Drop_commit then raise Exit;
         (* scripts: an UPDATE batch reports 3 rows, [FAIL] is a syntax error, [NOTAG] sends no CommandComplete
            (only ReadyForQuery: pgx's simple_query returns at an EmptyQueryResponse without reading the ReadyForQuery after it).
            The NOTAG reply is synthetic: a real server always sends CommandComplete or EmptyQueryResponse before
            ReadyForQuery; it stands for "a reply with no tag". exec_batch refuses a statement-free text before sending
            (nl/empty), so the EmptyQueryResponse path is never reached through it *)
         (match verb with
          | "UPDATE" -> send 'C' "UPDATE 3\000"
          | "FAIL" -> send 'E' "SERROR\000C42601\000Msyntax error at or near \"fail\"\000\000"
          | "NOTAG" -> ()
          | _ -> send 'C' (verb ^ "\000"));
         send 'Z' "I"
     | 'P' ->
         let name, pos = cstr body 0 in
         Hashtbl.replace stmts name (fst (cstr body pos));
         send '1' ""
     | 'D' -> (
         send 't' "\000\000";
         let name = fst (cstr body 1) in
         match Option.bind (Hashtbl.find_opt stmts name) rows_of with
         | Some (cols, _) -> send 'T' (row_description cols)
         | None -> send 'n' "")
     | 'C' -> send '3' ""
     | 'B' ->
         let stmt = fst (cstr body (snd (cstr body 0))) in
         bound := Option.value (Hashtbl.find_opt stmts stmt) ~default:"";
         if Atomic.exchange ctl.fail_bind false then begin
           send 'E' ("SERROR\000C26000\000Mprepared statement \"" ^ stmt ^ "\" does not exist\000\000");
           failed := true
         end
         else if not !failed then send '2' ""
     | 'E' when not !failed && Atomic.exchange ctl.drop_exec false -> raise Exit
     | 'E' when (not !failed) && rows_of !bound <> None ->
         let data = snd (Option.get (rows_of !bound)) in
         List.iter (fun r -> send 'D' (data_row r)) data;
         send 'C' (Printf.sprintf "SELECT %d\000" (List.length data))
     | 'E' when not !failed -> (
         match reply with
         | Tag tag -> send 'C' (tag ^ "\000")
         | Drop_commit -> send 'C' "UPDATE 1\000"
         | No_tag -> ()
         | Error_42p01 ->
             send 'E' "SERROR\000C42P01\000Mrelation \"t\" does not exist\000\000";
             failed := true)
     | 'S' ->
         failed := false;
         send 'Z' "I"
     | _ -> ());
    flush oc;
    if t <> 'X' then loop ()
  in
  (* the startup read sits inside the try: a client that closes early ends the thread, never leaves it blocked *)
  (try
     startup ();
     loop ()
   with _ -> ());
  Unix.close fd

(* every fake harness sets [inject_only] and restores it, so a connection the test did
   not inject raises instead of opening a socket; never set at registration (sql-live shares this process) *)
let with_inject_only f =
  let saved = !Nl_rt_sql_io.inject_only in
  Nl_rt_sql_io.inject_only := true;
  Fun.protect ~finally:(fun () -> Nl_rt_sql_io.inject_only := saved) f

(* every fake's socketpair: the server end reads and writes under a 20 s deadline, so a client that waits instead of
   refusing meets a closed socket, never a hang, and every [Thread.join] on a fake ends *)
let fake_pair () =
  let client, server = Unix.socketpair Unix.PF_UNIX Unix.SOCK_STREAM 0 in
  Unix.setsockopt_float server Unix.SO_RCVTIMEO 20.0;
  Unix.setsockopt_float server Unix.SO_SNDTIMEO 20.0;
  (client, server)

(* an fd's identity (device, inode), and whether that very socket is closed: the fd number is free or now names
   another file. Never a process-wide /proc/self/fd count, which another row's late close can move *)
let ident fd = let st = Unix.fstat fd in (st.Unix.st_dev, st.Unix.st_ino)
let is_closed (fd, id) = match Unix.fstat fd with st -> (st.Unix.st_dev, st.Unix.st_ino) <> id | exception Unix.Unix_error (Unix.EBADF, _, _) -> true
let tracked fd = (fd, ident fd)

(* [body] gets a connection whose socket is one end of a socketpair; the fake server holds the other *)
let with_fake ?(read_only = false) ?ctl ?auth reply body =
  with_inject_only @@ fun () ->
  texts := [];
  let client, server = fake_pair () in
  let seen = ref [] in
  let th = Thread.create (serve ?ctl ?auth reply seen) server in
  Nl_rt_sql_io.inject := Some (client, client);
  (* cleanup runs on every path, a failed connect included: an unconsumed inject means the runtime never took the
     client end, so it is closed here (which also ends the server thread's startup read); a consumed one is closed by
     Q.close or by open_session's error path *)
  let cleanup () =
    if !Nl_rt_sql_io.inject <> None then begin
      Nl_rt_sql_io.inject := None;
      try Unix.close client with _ -> ()
    end;
    Thread.join th
  in
  Fun.protect ~finally:cleanup (fun () ->
      Eio_main.run (fun env ->
          let net = (Eio.Stdenv.net env :> Nl_rt_eio.net) in
          let cfg = Q.make_config ~host:"nl-fake.invalid" ~port:1 ~user:"u" ~password:(Nl_rt.Secret.of_string "p") ~database:"d" in
          match (if read_only then Q.connect_read_only else Q.connect) net cfg with
          | Error _ -> failwith "connect over the socketpair failed"
          | Ok c ->
              if !Nl_rt_sql_io.inject <> None then failwith "inject not consumed";
              Fun.protect ~finally:(fun () -> Q.close c) (fun () -> body c)));
  List.rev !seen

let update = S.write_query "update t set v = 1" S.no_params S.no_rows S.any_conflict_of_sql

let show = function
  | Nl_rt.Outcome.Done n -> "Done " ^ string_of_int n
  | Refused (Q.Failed (Q.Query (a, b))) -> Printf.sprintf "Refused (Failed (Query (%S, %S)))" a b
  | Unknown (Q.Failed (Q.Query (a, b))) -> Printf.sprintf "Unknown (Failed (Query (%S, %S)))" a b
  | Refused _ -> "Refused _"
  | Unknown _ -> "Unknown _"

let show_tag = function None -> "None" | Some t -> Printf.sprintf "Some %S" t
let show_seen l = String.init (List.length l) (List.nth l)

let init () =
  Run.register "sql-io: exec_count over the socketpair" (fun () ->
    let seen =
      with_fake (Tag "UPDATE 3") (fun c ->
          Run.eq ~show:show_tag (Q.last_tag c) (Some "SET");
          Run.eq ~show (Q.exec_count c update ()) (Done 3);
          Run.eq ~show (Q.exec_count c update ()) (Done 3);
          Run.eq ~show:show_tag (Q.last_tag c) (Some "UPDATE 3"))
    in
    (* SET DateStyle; Parse, Describe; then Bind/Execute/Sync twice from the statement cache *)
    Run.eq ~show:show_seen seen [ 'Q'; 'P'; 'H'; 'D'; 'H'; 'B'; 'E'; 'S'; 'B'; 'E'; 'S'; 'X' ]);
  Run.register "sql-io: BEGIN's tag is not read" (fun () ->
    let seen =
      with_fake (Tag "UPDATE 3") (fun c ->
          let o = Q.transaction c (fun inner -> Ok (Q.exec_count inner update ())) in
          match o with Done r -> Run.eq ~show r (Done 3) | _ -> failwith "transaction")
    in
    Run.eq ~show:show_seen seen [ 'Q'; 'Q'; 'P'; 'H'; 'D'; 'H'; 'B'; 'E'; 'S'; 'Q'; 'X' ];
    (* an execute that sends no CommandComplete: the BEGIN tag before it is cleared, not counted *)
    ignore
      (with_fake No_tag (fun c ->
           let o = Q.transaction c (fun inner -> Ok (Q.exec_count inner update ())) in
           match o with
           | Done r -> Run.eq ~show r (Unknown (Failed (Query ("tag", ""))))
           | _ -> failwith "transaction")));
  Run.register "sql-io: ErrorResponse on execute is Refused, no tag" (fun () ->
    ignore
      (with_fake Error_42p01 (fun c ->
           Run.eq ~show (Q.exec_count c update ()) (Refused (Failed (Query ("42P01", "relation \"t\" does not exist"))));
           Run.eq ~show:show_tag (Q.last_tag c) None)));
  Run.register "sql-io: an uncountable tag is Unknown" (fun () ->
    ignore
      (with_fake (Tag "SELECT 1") (fun c ->
           Run.eq ~show (Q.exec_count c update ()) (Unknown (Failed (Query ("tag", "SELECT 1"))));
           (* exec does not clear the tag; the Io records its execute's tag as for any statement *)
           Run.eq ~show:(fun o -> match o with Nl_rt.Outcome.Done _ -> "Done" | _ -> "other") (Q.exec c update ()) (Done []);
           Run.eq ~show:show_tag (Q.last_tag c) (Some "SELECT 1"))));
  (* exec_batch is one simple query; its count is the tag's, cleared before the query *)
  let show_batch = function
    | Ok None -> "Ok None"
    | Ok (Some n) -> Printf.sprintf "Ok (Some %d)" n
    | Error (Q.Query (a, b)) -> Printf.sprintf "Error (Query (%S, %S))" a b
    | Error (Q.Connection m) -> Printf.sprintf "Error (Connection %S)" m
    | Error (Q.Decode _) -> "Error (Decode _)"
  in
  Run.register "sql-io: exec_batch CREATE TABLE None, UPDATE 3, ErrorResponse" (fun () ->
    let seen =
      with_fake No_tag (fun c ->
          Run.eq ~show:show_batch (Q.exec_batch c "create table t (id int primary key)") (Ok None);
          Run.eq ~show:show_tag (Q.last_tag c) (Some "CREATE");
          Run.eq ~show:show_batch (Q.exec_batch c "update t set v = 1; update t set v = 2") (Ok (Some 3));
          Run.eq ~show:show_batch (Q.exec_batch c "fail here")
            (Error (Query ("42601", "syntax error at or near \"fail\"")));
          Run.eq ~show:show_tag (Q.last_tag c) None;
          (* a server error leaves the socket in sync: the next batch runs *)
          Run.eq ~show:show_batch (Q.exec_batch c "update t set v = 3") (Ok (Some 3)))
    in
    Run.eq ~show:show_seen seen [ 'Q'; 'Q'; 'Q'; 'Q'; 'Q'; 'X' ]);
  (* a statement-free text is refused client-side; nothing is sent, the session stays in sync *)
  Run.register "sql-io: exec_batch refuses a text with no statement before sending" (fun () ->
    let seen =
      with_fake No_tag (fun c ->
          List.iter
            (fun t -> Run.eq ~show:show_batch (Q.exec_batch c t) (Error (Query ("nl/empty", "no statement"))))
            [ ""; "   \n"; "-- only a comment\n"; "/* block */"; ";"; " ; -- c\n;" ];
          Run.eq ~show:show_batch (Q.exec_batch c "update t set v = 1") (Ok (Some 3)))
    in
    (* SET DateStyle, then the one update: the refused texts sent nothing *)
    Run.eq ~show:show_seen seen [ 'Q'; 'Q'; 'X' ]);
  Run.register "sql-io: exec_batch clears the tag (UPDATE 3 and BEGIN do not leak)" (fun () ->
    ignore
      (with_fake No_tag (fun c ->
           Run.eq ~show:show_batch (Q.exec_batch c "update t set v = 1") (Ok (Some 3));
           Run.eq ~show:show_batch (Q.exec_batch c "notag") (Ok None);
           Run.eq ~show:show_tag (Q.last_tag c) None;
           (* BEGIN sets the tag; exec_batch clears it and the batch sends none: nothing is left to read *)
           let o =
             Q.transaction c (fun inner ->
                 Run.eq ~show:show_tag (Q.last_tag inner) (Some "BEGIN");
                 let r = Q.exec_batch inner "notag" in
                 Ok (r, Q.last_tag inner))
           in
           match o with
           | Done (r, tag) ->
               Run.eq ~show:show_batch r (Ok None);
               Run.eq ~show:show_tag tag None
           | _ -> failwith "transaction")))

(* Over the socketpair fake: the sql.nli sentences on transactions and pools that need a connection (each test is
   named by the sentence it pins); fetch with rows on the wire, the statement cache, 26000 eviction, a dropped socket,
   the lazy pools, the semaphore at n = 1, the inject_only guard. Every pool here has n = 1 (inject is one slot,
   re-armed per connection). *)
let read1 = S.read_query "select 1" S.no_params S.no_rows

let posts_text = "select id, title from posts"

let posts_rows = ([ "id"; "title" ], [ [ Some "1"; Some "first" ]; [ Some "2"; None ] ])

let posts =
  S.read_query posts_text S.no_params (fun row ->
      match (List.assoc_opt "id" row, List.assoc_opt "title" row) with
      | Some (Some id), Some title -> Ok (id, title)
      | Some None, _ -> Error (S.Null_column "id")
      | None, _ -> Error (S.Missing_column "id")
      | Some (Some _), None -> Error (S.Missing_column "title"))

let posts_ctl () = { (no_ctl ()) with rows = [ (posts_text, posts_rows) ] }

let show_posts l =
  String.concat "; " (List.map (fun (id, t) -> Printf.sprintf "(%S, %s)" id (match t with None -> "None" | Some s -> Printf.sprintf "Some %S" s)) l)

let show_error = function
  | Q.Connection m -> Printf.sprintf "Connection %S" m
  | Q.Query (a, b) -> Printf.sprintf "Query (%S, %S)" a b
  | Q.Decode _ -> "Decode _"

let show_fetch = function Ok l -> "Ok [" ^ show_posts l ^ "]" | Error e -> "Error (" ^ show_error e ^ ")"

let show_pooled show_ok = function
  | Ok x -> "Ok " ^ show_ok x
  | Error (Q.Pool_error e) -> "Error (Pool_error (" ^ show_error e ^ "))"
  | Error (Q.Returned e) -> "Error (Returned (" ^ show_error e ^ "))"

let count c l = List.length (List.filter (fun t -> t = c) l)
let expected_posts = [ ("1", Some "first"); ("2", None) ]

(* one fake server on a socketpair, armed as the next connection; [finish] closes an unconsumed client end and joins *)
type fake = { client : Unix.file_descr; server : Unix.file_descr; ids : (Unix.file_descr * (int * int)) list; th : Thread.t; seen : char list ref }

let arm ?ctl reply =
  let client, server = fake_pair () in
  let ids = [ tracked client; tracked server ] in
  let seen = ref [] in
  let th = Thread.create (serve ?ctl reply seen) server in
  Nl_rt_sql_io.inject := Some (client, client);
  { client; server; ids; th; seen }

let finish f =
  (match !Nl_rt_sql_io.inject with
   | Some (r, _) when r = f.client ->
       Nl_rt_sql_io.inject := None;
       (try Unix.close f.client with _ -> ())
   | _ -> ());
  Thread.join f.th

let seen_of f = List.rev !(f.seen)

(* [body] runs under the guard inside Eio with the fake config; [fakes] are finished afterwards on every path *)
let with_pool_env body =
  let fakes = ref [] in
  let arm' ?ctl reply =
    let f = arm ?ctl reply in
    fakes := f :: !fakes;
    f
  in
  with_inject_only (fun () ->
      Fun.protect
        ~finally:(fun () -> List.iter finish !fakes)
        (fun () ->
          Eio_main.run (fun env ->
              let net = (Eio.Stdenv.net env :> Nl_rt_eio.net) in
              let cfg = Q.make_config ~host:"nl-fake.invalid" ~port:1 ~user:"u" ~password:(Nl_rt.Secret.of_string "p") ~database:"d" in
              body net cfg arm')))

let guard_msg = "Nl_rt_sql_io: inject_only set and no injected connection"

let init_wire () =
  Run.register "sql-io: fetch decodes the DataRows of a RowDescription, a NULL cell as None" (fun () ->
    let seen = with_fake ~ctl:(posts_ctl ()) (Tag "UPDATE 3") (fun c -> Run.eq ~show:show_fetch (Q.fetch c posts ()) (Ok expected_posts)) in
    Run.eq ~show:show_seen seen [ 'Q'; 'P'; 'H'; 'D'; 'H'; 'B'; 'E'; 'S'; 'X' ]);
  Run.register "sql-io: two fetches of one text send one Parse (the statement cache)" (fun () ->
    let seen =
      with_fake ~ctl:(posts_ctl ()) (Tag "UPDATE 3") (fun c ->
          Run.eq ~show:show_fetch (Q.fetch c posts ()) (Ok expected_posts);
          Run.eq ~show:show_fetch (Q.fetch c posts ()) (Ok expected_posts))
    in
    Run.eq (count 'P' seen) 1;
    Run.eq (count 'B' seen) 2);
  Run.register "sql-io: a 26000 at Bind is Error (Query 26000) on that call; the next call prepares again" (fun () ->
    let ctl = posts_ctl () in
    let seen =
      with_fake ~ctl (Tag "UPDATE 3") (fun c ->
          Run.eq ~show:show_fetch (Q.fetch c posts ()) (Ok expected_posts);
          Atomic.set ctl.fail_bind true;
          Run.eq ~show:show_fetch (Q.fetch c posts ()) (Error (Query ("26000", "prepared statement \"nl_0\" does not exist")));
          Run.eq ~show:show_fetch (Q.fetch c posts ()) (Ok expected_posts))
    in
    (* the evicted statement is closed (one Close) and the third fetch parses it again *)
    Run.eq (count 'P' seen) 2;
    Run.eq (count 'C' seen) 1;
    Run.eq (count 'B' seen) 3);
  Run.register "sql-io: a dropped socket is Returned (Connection _) and the slot reconnects on its next take" (fun () ->
    with_pool_env (fun net cfg arm ->
        let ctl = posts_ctl () in
        ignore (arm ~ctl (Tag "UPDATE 3"));
        match Q.pool_lazy net cfg 1 with
        | Error e -> failwith ("pool_lazy: " ^ show_error e)
        | Ok p ->
            Fun.protect ~finally:(fun () -> Q.close_pool p) (fun () ->
                let use () = Q.with_conn p (fun c -> Q.fetch c posts ()) in
                Run.eq ~show:(show_pooled show_posts) (use ()) (Ok expected_posts);
                Atomic.set ctl.drop_exec true;
                Run.eq ~show:(show_pooled show_posts) (use ()) (Error (Returned (Connection "connection closed by the server")));
                let two = arm ~ctl:(posts_ctl ()) (Tag "UPDATE 3") in
                Run.eq ~show:(show_pooled show_posts) (use ()) (Ok expected_posts);
                Run.eq (!Nl_rt_sql_io.inject = None) true;
                (* the new session starts over: SET DateStyle, then a fresh Parse *)
                Run.eq ~show:show_seen (List.filteri (fun i _ -> i < 2) (seen_of two)) [ 'Q'; 'P' ])));
  Run.register "sql-io: pool-read-only-lazy sends SET default_transaction_read_only = on at its first with-conn" (fun () ->
    texts := [];
    with_pool_env (fun net cfg arm ->
        ignore (arm (Tag "UPDATE 3"));
        match Q.pool_read_only_lazy net cfg 1 with
        | Error e -> failwith ("pool_read_only_lazy: " ^ show_error e)
        | Ok p ->
            Fun.protect ~finally:(fun () -> Q.close_pool p) (fun () ->
                Run.eq (!texts = []) true;
                Run.eq ~show:(show_pooled (fun () -> "()")) (Q.with_conn p (fun _ -> Ok ())) (Ok ())));
    Run.eq ~show:(String.concat " | ") (List.rev !texts) [ "SET DateStyle = ISO"; "SET default_transaction_read_only = on" ]);
  (* the eager pool-read-only sends the SET at connect, before any with-conn *)
  Run.register "sql-io: pool-read-only sends SET default_transaction_read_only = on when the pool is made" (fun () ->
    texts := [];
    with_pool_env (fun net cfg arm ->
        ignore (arm (Tag "UPDATE 3"));
        match Q.pool_read_only net cfg 1 with
        | Error e -> failwith ("pool_read_only: " ^ show_error e)
        | Ok p ->
            Fun.protect ~finally:(fun () -> Q.close_pool p) (fun () ->
                Run.eq (!Nl_rt_sql_io.inject = None) true;
                Run.eq ~show:(String.concat " | ") (List.rev !texts) [ "SET DateStyle = ISO"; "SET default_transaction_read_only = on" ])));
  (* closing a broken session closes its socket. The fake closes its end on the dropped Execute, so the
     client's Terminate flush raises EPIPE inside pgx's close and pgx's own close_in never runs.
     Tracked by identity (device, inode), never by a process-wide fd count another row's late close could move:
     after fake one's first fetch client1 (in the pool) and server1 (in fake one's thread) are open. The dropped fetch
     returns only after the client read EOF, which needs server1 closed (serve's tail closes it), and with_conn then
     closes the broken session, so both are closed. After the reconnect client2 is the pooled session (open) and
     client1 stays closed: a leaked client1 fails the row *)
  Run.register "sql-io: a dropped socket's reconnect leaves no fd behind" (fun () ->
    with_pool_env (fun net cfg arm ->
        let ctl = posts_ctl () in
        let one = arm ~ctl (Tag "UPDATE 3") in
        match Q.pool_lazy net cfg 1 with
        | Error e -> failwith ("pool_lazy: " ^ show_error e)
        | Ok p ->
            Fun.protect ~finally:(fun () -> Q.close_pool p) (fun () ->
                let use () = Q.with_conn p (fun c -> Q.fetch c posts ()) in
                Run.eq ~show:(show_pooled show_posts) (use ()) (Ok expected_posts);
                Run.eq (List.exists is_closed one.ids) false;
                Atomic.set ctl.drop_exec true;
                Run.eq ~show:(show_pooled show_posts) (use ()) (Error (Returned (Connection "connection closed by the server")));
                Run.eq (List.for_all is_closed one.ids) true;
                let two = arm ~ctl:(posts_ctl ()) (Tag "UPDATE 3") in
                Run.eq ~show:(show_pooled show_posts) (use ()) (Ok expected_posts);
                Run.eq (!Nl_rt_sql_io.inject = None) true;
                (* client two is the pooled session now; client one stays closed *)
                Run.eq (is_closed (List.hd two.ids)) false;
                Run.eq (List.for_all is_closed one.ids) true)));
  Run.register "sql-io: a lazy pool connects nothing at creation and connects on the first with-conn" (fun () ->
    with_pool_env (fun net cfg arm ->
        let f = arm (Tag "UPDATE 3") in
        Run.eq ~show:show_error
          (match Q.pool_lazy net cfg 0 with Error e -> e | Ok _ -> Q.Connection "Ok")
          (Connection "pool size must be at least 1");
        match Q.pool_lazy net cfg 1 with
        | Error e -> failwith ("pool_lazy: " ^ show_error e)
        | Ok p ->
            Fun.protect ~finally:(fun () -> Q.close_pool p) (fun () ->
                (* nothing taken: the inject is still armed and the fake saw no startup *)
                Run.eq (!Nl_rt_sql_io.inject <> None) true;
                Run.eq ~show:(show_pooled show_posts) (Q.with_conn p (fun c -> Q.fetch c read1 () |> Result.map (fun _ -> []))) (Ok []);
                Run.eq (!Nl_rt_sql_io.inject = None) true;
                (* the second take reuses the live slot: no connect, so the guard never fires *)
                Run.eq ~show:(show_pooled show_posts) (Q.with_conn p (fun c -> Q.fetch c read1 () |> Result.map (fun _ -> []))) (Ok []);
                Run.eq (count 'Q' (seen_of f)) 1)));
  Run.register "sql-io: a lazy pool's failed connect is Pool_error and the slot stays Empty" (fun () ->
    with_pool_env (fun net cfg arm ->
        match Q.pool_lazy net cfg 1 with
        | Error e -> failwith ("pool_lazy: " ^ show_error e)
        | Ok p ->
            Fun.protect ~finally:(fun () -> Q.close_pool p) (fun () ->
                let use () = Q.with_conn p (fun c -> Q.fetch c posts ()) in
                Run.eq ~show:(show_pooled show_posts) (use ()) (Error (Pool_error (Connection guard_msg)));
                Run.eq ~show:(show_pooled show_posts) (use ()) (Error (Pool_error (Connection guard_msg)));
                (* what n = 1 shows: a failed lazy take is Pool_error and, once armed, the next take connects and
                   succeeds; a slot lost from the free list would look the same here, through with_conn's
                   [] -> Empty fallback, so this row does not tell a lost slot from an Empty one *)
                ignore (arm ~ctl:(posts_ctl ()) (Tag "UPDATE 3"));
                Run.eq ~show:(show_pooled show_posts) (use ()) (Ok expected_posts))));
  Run.register "sql-io: n = 1 and two fibers: the second waits on the slot" (fun () ->
    let log = ref [] in
    let note s = log := s :: !log in
    with_pool_env (fun net cfg arm ->
        let f = arm ~ctl:(posts_ctl ()) (Tag "UPDATE 3") in
        match Q.pool_lazy net cfg 1 with
        | Error e -> failwith ("pool_lazy: " ^ show_error e)
        | Ok p ->
            Fun.protect ~finally:(fun () -> Q.close_pool p) (fun () ->
                let a, b =
                  Eio.Fiber.pair
                    (fun () ->
                      Q.with_conn p (fun c ->
                          note "a in";
                          let r = Q.fetch c posts () in
                          Eio.Fiber.yield ();
                          note "a out";
                          r))
                    (fun () ->
                      note "b wants";
                      Q.with_conn p (fun c ->
                          note "b in";
                          let r = Q.fetch c posts () in
                          note "b out";
                          r))
                in
                Run.eq ~show:(show_pooled show_posts) a (Ok expected_posts);
                Run.eq ~show:(show_pooled show_posts) b (Ok expected_posts);
                (* one connection served both: one startup, one Parse *)
                Run.eq (count 'Q' (seen_of f)) 1;
                Run.eq (count 'P' (seen_of f)) 1));
    let l = List.rev !log in
    let at s = let rec go i = function [] -> failwith ("no " ^ s) | x :: r -> if x = s then i else go (i + 1) r in go 0 l in
    Run.eq (at "b wants" < at "a out") true;
    Run.eq (at "a out" < at "b in") true);
  Run.register "sql-io: inject_only with nothing injected: connect is Error (Connection _), no socket" (fun () ->
    with_pool_env (fun net cfg _ ->
        Run.eq (!Nl_rt_sql_io.inject = None) true;
        Run.eq ~show:show_error (match Q.connect net cfg with Error e -> e | Ok _ -> Q.Connection "Ok") (Connection guard_msg);
        Run.eq ~show:show_error (match Q.connect_read_only net cfg with Error e -> e | Ok _ -> Q.Connection "Ok") (Connection guard_msg);
        Run.eq ~show:show_error (match Q.pool net cfg 1 with Error e -> e | Ok _ -> Q.Connection "Ok") (Connection guard_msg)));
  (* the fakes never name a loopback address or the Postgres port; needles built by concatenation so this row
     does not match itself. This is a tripwire, not a guard (concatenation, 0x1538 and 5_432 all pass it); the
     guard is inject_only, which refuses any connection a test did not inject *)
  Run.register "sql-io: the socketpair tests name no loopback host and no Postgres port" (fun () ->
    let src = Run.read "nl/tests/unit/test_sql_io.ml" in
    List.iter
      (fun needle ->
        let n = String.length needle in
        let rec go i = i + n <= String.length src && (String.sub src i n = needle || go (i + 1)) in
        if go 0 then failwith ("test_sql_io.ml names " ^ needle))
      [ "local" ^ "host"; "127" ^ "."; "::" ^ "1"; "54" ^ "32"; "inet_addr_" ^ "loopback"; "ADDR_" ^ "INET" ])

(* the startup the runtime performs, over the socketpair fake. Every server side below is
   synthetic, built from the Postgres v3 protocol and RFC 5802/7677, never captured from a server *)
let auth_pw = "pw-Zq9-not-in-any-text"

let int32_be n = let b = Buffer.create 4 in Buffer.add_int32_be b (Int32.of_int n); Buffer.contents b
let auth_req code rest = int32_be code ^ rest

(* one typed client message *)
let read_msg ic =
  let t = input_char ic in
  (t, really_input_string ic (input_binary_int ic - 4))

(* [true] when the client wrote anything more before it closed the socket *)
let wrote_after ic = try ignore (input_char ic); true with End_of_file | Sys_error _ -> false

let ready send =
  send 'S' "server_version\00017.0\000";
  send 'K' (int32_be 4242 ^ int32_be 7);
  send 'Z' "I"

let trust _ send =
  send 'R' (auth_req 0 "");
  send 'S' "server_version\00017.0\000";
  send 'S' "client_encoding\000UTF8\000";
  send 'K' (int32_be 4242 ^ int32_be 7);
  send 'Z' "I"

(* the SASLInitialResponse body: mechanism, then the length-prefixed client-first message *)
let sasl_initial body =
  let mech, pos = cstr body 0 in
  (mech, String.sub body (pos + 4) (String.length body - pos - 4))

let error_body code msg = "SFATAL\000VFATAL\000C" ^ code ^ "\000M" ^ msg ^ "\000\000"

let with_scram_fixed v f =
  let saved = !Nl_rt_sql_io.scram_fixed in
  Nl_rt_sql_io.scram_fixed := v;
  Fun.protect ~finally:(fun () -> Nl_rt_sql_io.scram_fixed := saved) f

(* a connect that is refused: the result's text, after checking the injected fd is closed, the credentials table
   is empty and the text holds no password *)
let refused ?(password = auth_pw) ?(user = "u") ?(database = "d") auth =
  with_inject_only @@ fun () ->
  Eio_main.run @@ fun env ->
  let net = (Eio.Stdenv.net env :> Nl_rt_eio.net) in
  let cfg = Q.make_config ~host:"nl-fake.invalid" ~port:1 ~user ~password:(Nl_rt.Secret.of_string password) ~database in
  let client, server = fake_pair () in
  let ids = [ tracked client; tracked server ] in
  let th = Thread.create (serve ~auth No_tag (ref [])) server in
  Nl_rt_sql_io.inject := Some (client, client);
  let r = Q.connect net cfg in
  (match r with Ok c -> Q.close c | Error _ -> ());
  if !Nl_rt_sql_io.inject <> None then begin
    Nl_rt_sql_io.inject := None;
    (try Unix.close client with _ -> ());
    failwith "inject not consumed"
  end;
  Thread.join th;
  (* this row's own two sockets are closed, the client end by the runtime *)
  Run.eq (List.for_all is_closed ids) true;
  Run.eq ~show:string_of_int (Nl_rt_sql_io.credentials_pending ()) 0;
  let text = match r with Ok _ -> "Ok" | Error (Q.Connection m) -> m | Error e -> show_error e in
  let has s n = let k = String.length n in
    let rec go i = i + k <= String.length s && (String.sub s i k = n || go (i + 1)) in go 0 in
  if has text password then failwith "the error text holds the password";
  text

(* RFC 7677 §3 *)
let rfc_nonce = "rOprNGfwEbeRWgbNEkqO"
let rfc_first = "n,,n=user,r=" ^ rfc_nonce
let rfc_server_first = "r=rOprNGfwEbeRWgbNEkqO%hvYDpWUa2RaTCAfuxFIlj)hNlF$k0,s=W22ZaJ0SNY7soEsUEjb6gQ==,i=4096"
let rfc_final = "c=biws,r=rOprNGfwEbeRWgbNEkqO%hvYDpWUa2RaTCAfuxFIlj)hNlF$k0,p=dHzbZapWIk4jUhN+Ute9ytag9zjfMHgsqmmiz7AndVQ="
let rfc_server_final = "v=6rriTRBi23WpRR/wtup+mMhUZUn/dB5nLTJRsjl95G4="

(* a SCRAM server: offers [mechs], answers the client-first with [server_first cf], the client-final with
   [server_final] under [final_code] (12, SASLFinal), then runs [after] (AuthenticationOk and ready); [log] gets the
   client's two messages *)
let scram_server ?(mechs = "SCRAM-SHA-256\000") ?(final_code = 12) ?(after = fun send -> send 'R' (auth_req 0 ""); ready send)
    ~server_first ~server_final log ic send =
  send 'R' (auth_req 10 (mechs ^ "\000"));
  let t, body = read_msg ic in
  if t <> 'p' then raise Exit;
  let mech, cf = sasl_initial body in
  log := [ mech; cf ];
  send 'R' (auth_req 11 (server_first cf));
  let t, final = read_msg ic in
  if t <> 'p' then raise Exit;
  log := !log @ [ final ];
  send 'R' (auth_req final_code server_final);
  after send

let is_b64 c = match c with 'A' .. 'Z' | 'a' .. 'z' | '0' .. '9' | '+' | '/' | '=' -> true | _ -> false

let init_auth () =
  Run.register "sql-scram: nl sends the StartupMessage: protocol 3.0, user, database" (fun () ->
    ignore (with_fake (Tag "UPDATE 3") (fun _ -> ()));
    Run.eq ~show:(Printf.sprintf "%S") (List.hd !startups) ("\000\003\000\000user\000u\000database\000d\000\000"));
  Run.register "sql-scram: trust with ParameterStatus and BackendKeyData: ready, the first fetch works" (fun () ->
    ignore
      (with_fake ~ctl:(posts_ctl ()) ~auth:trust (Tag "UPDATE 3") (fun c ->
           Run.eq ~show:show_fetch (Q.fetch c posts ()) (Ok expected_posts)));
    Run.eq ~show:string_of_int (Nl_rt_sql_io.credentials_pending ()) 0);
  Run.register "sql-scram: md5 answers pgx's formula with the salt" (fun () ->
    let got = ref "" in
    let auth ic send =
      send 'R' (auth_req 5 "\001\002\003\004");
      let t, body = read_msg ic in
      if t <> 'p' then raise Exit;
      got := body;
      send 'R' (auth_req 0 "");
      ready send
    in
    let hex s = Digest.to_hex (Digest.string s) in
    with_inject_only (fun () ->
        Eio_main.run (fun env ->
            let net = (Eio.Stdenv.net env :> Nl_rt_eio.net) in
            let cfg = Q.make_config ~host:"nl-fake.invalid" ~port:1 ~user:"u" ~password:(Nl_rt.Secret.of_string "pencil") ~database:"d" in
            let client, server = fake_pair () in
            let th = Thread.create (serve ~auth (Tag "UPDATE 3") (ref [])) server in
            Nl_rt_sql_io.inject := Some (client, client);
            (match Q.connect net cfg with Ok c -> Q.close c | Error e -> failwith (show_error e));
            Thread.join th));
    Run.eq ~show:(Printf.sprintf "%S") !got ("md5" ^ hex (hex ("pencil" ^ "u") ^ "\001\002\003\004") ^ "\000"));
  Run.register "sql-scram: the RFC 7677 vector: client-final equals the RFC's, the server signature verifies" (fun () ->
    let log = ref [] in
    with_scram_fixed (Some ("user", rfc_nonce)) (fun () ->
        with_inject_only (fun () ->
            Eio_main.run (fun env ->
                let net = (Eio.Stdenv.net env :> Nl_rt_eio.net) in
                let cfg = Q.make_config ~host:"nl-fake.invalid" ~port:1 ~user:"u" ~password:(Nl_rt.Secret.of_string "pencil") ~database:"d" in
                let client, server = fake_pair () in
                let auth = scram_server ~server_first:(fun _ -> rfc_server_first) ~server_final:rfc_server_final log in
                let th = Thread.create (serve ~auth (Tag "UPDATE 3") (ref [])) server in
                Nl_rt_sql_io.inject := Some (client, client);
                (match Q.connect net cfg with Ok c -> Q.close c | Error e -> failwith (show_error e));
                Thread.join th)));
    Run.eq ~show:(String.concat " | ") !log [ "SCRAM-SHA-256"; rfc_first; rfc_final ]);
  Run.register "sql-scram: production client-first is n,,n=,r=<24 base64 chars> (no fixed nonce)" (fun () ->
    let log = ref [] in
    let auth ic send =
      send 'R' (auth_req 10 "SCRAM-SHA-256\000\000");
      let _, body = read_msg ic in
      log := [ snd (sasl_initial body) ];
      raise Exit
    in
    (* scram_fixed set but inject_only cleared would be ignored; here inject_only is set and the seam is None *)
    let text = with_scram_fixed None (fun () -> refused auth) in
    Run.eq ~show:Fun.id text "connection closed by the server";
    match !log with
    | [ cf ] ->
        Run.eq ~show:string_of_int (String.length cf) 32;
        Run.eq ~show:Fun.id (String.sub cf 0 8) "n,,n=,r=";
        Run.eq (String.for_all is_b64 (String.sub cf 8 24)) true
    | _ -> failwith "no client-first");
  let rfc_refused ?final_code ?after ~server_first ~server_final () =
    with_scram_fixed (Some ("user", rfc_nonce)) (fun () ->
        refused ~password:"pencil" (scram_server ?final_code ?after ~server_first:(fun _ -> server_first) ~server_final (ref [])))
  in
  Run.register "sql-scram: a wrong server signature is refused" (fun () ->
    Run.eq ~show:Fun.id
      (rfc_refused ~server_first:rfc_server_first ~server_final:"v=AAAATRBi23WpRR/wtup+mMhUZUn/dB5nLTJRsjl95G4=" ())
      "scram: server signature mismatch");
  Run.register "sql-scram: a server nonce that does not extend the client nonce is refused" (fun () ->
    Run.eq ~show:Fun.id
      (rfc_refused ~server_first:"r=XOprNGfwEbeRWgbNEkqO%hvYD,s=W22ZaJ0SNY7soEsUEjb6gQ==,i=4096" ~server_final:rfc_server_final ())
      "scram: server nonce does not extend the client nonce";
    Run.eq ~show:Fun.id
      (rfc_refused ~server_first:("r=" ^ rfc_nonce ^ ",s=W22ZaJ0SNY7soEsUEjb6gQ==,i=4096") ~server_final:rfc_server_final ())
      "scram: server nonce does not extend the client nonce");
  Run.register "sql-scram: an iteration count of 0 or 1000001 is refused" (fun () ->
    List.iter
      (fun i ->
        Run.eq ~show:Fun.id
          (rfc_refused ~server_first:("r=" ^ rfc_nonce ^ "%hv,s=W22ZaJ0SNY7soEsUEjb6gQ==,i=" ^ i) ~server_final:rfc_server_final ())
          "scram: iteration count out of range")
      [ "0"; "1000001"; "-1"; "x" ]);
  (* the rows below are refusals, each through [refused] (fd closed, table empty, no password) *)
  let sf rest = "r=" ^ rfc_nonce ^ "%hv," ^ rest in
  Run.register "sql-scram: an iteration count that is not plain decimal digits is refused" (fun () ->
    List.iter
      (fun i ->
        Run.eq ~show:Fun.id
          (rfc_refused ~server_first:(sf ("s=W22ZaJ0SNY7soEsUEjb6gQ==,i=" ^ i)) ~server_final:rfc_server_final ())
          "scram: iteration count out of range")
      [ "0x1000"; "1_000"; "+5"; " 5"; "4096 "; ""; "0o17"; "99999999999999999999999" ]);
  Run.register "sql-scram: a server-first with m= is refused (RFC 5802 5.1)" (fun () ->
    List.iter
      (fun first ->
        Run.eq ~show:Fun.id (rfc_refused ~server_first:first ~server_final:rfc_server_final ())
          "scram: server-first message carries a mandatory extension (m=); refused")
      [ "m=ext," ^ rfc_server_first; rfc_server_first ^ ",m=ext"; sf "m=x,s=W22ZaJ0SNY7soEsUEjb6gQ==,i=4096" ]);
  Run.register "sql-scram: a server-first whose first three attributes are not r, s, i is refused" (fun () ->
    List.iter
      (fun first ->
        Run.eq ~show:Fun.id (rfc_refused ~server_first:first ~server_final:rfc_server_final ())
          "scram: malformed server-first message")
      [ "s=W22ZaJ0SNY7soEsUEjb6gQ==,r=" ^ rfc_nonce ^ "%hv,i=4096";
        sf "i=4096,s=W22ZaJ0SNY7soEsUEjb6gQ==";
        sf "s=W22ZaJ0SNY7soEsUEjb6gQ==";
        "x," ^ rfc_server_first;
        "" ]);
  Run.register "sql-scram: a salt that is not base64 is refused" (fun () ->
    Run.eq ~show:Fun.id
      (rfc_refused ~server_first:(sf "s=!!!,i=4096") ~server_final:rfc_server_final ())
      "scram: malformed salt");
  Run.register "sql-scram: AuthenticationOk in place of SASLFinal is refused" (fun () ->
    Run.eq ~show:Fun.id
      (rfc_refused ~final_code:0 ~after:(fun _ -> ()) ~server_first:rfc_server_first ~server_final:"" ())
      "scram: unexpected message during the SASL exchange");
  (* a verified SASLFinal then a second authentication request: nothing more is written, the text is fixed *)
  let after_sasl req =
    let wrote = ref true in
    let text =
      with_scram_fixed (Some ("user", rfc_nonce)) (fun () ->
          refused ~password:"pencil" (fun ic send ->
              scram_server ~after:(fun send -> send 'R' req) ~server_first:(fun _ -> rfc_server_first)
                ~server_final:rfc_server_final (ref []) ic send;
              wrote := wrote_after ic;
              (* the fake closes here: a client that answered and now waits gets end of file *)
              raise Exit))
    in
    Run.eq ~show:string_of_bool !wrote false;
    text
  in
  Run.register "sql-scram: a second SASL request after the SASL exchange is refused" (fun () ->
    Run.eq ~show:Fun.id (after_sasl (auth_req 10 "SCRAM-SHA-256\000\000"))
      "scram: authentication request after the SASL exchange; refused");
  Run.register "sql-scram: md5, cleartext or SASLContinue after the SASL exchange is refused" (fun () ->
    List.iter
      (fun req -> Run.eq ~show:Fun.id (after_sasl req) "scram: authentication request after the SASL exchange; refused")
      [ auth_req 5 "\001\002\003\004"; auth_req 3 ""; auth_req 11 rfc_server_first; auth_req 12 rfc_server_final ]);
  Run.register "sql-scram: a NUL in the user or database is refused before anything is written" (fun () ->
    List.iter
      (fun (user, database) ->
        let before = List.length !startups in
        let text = refused ~user ~database trust in
        Run.eq ~show:Fun.id text "startup parameter holds a NUL byte; refused";
        Run.eq ~show:string_of_int (List.length !startups) before)
      [ ("u\000hidden-Kq7", "d"); ("u", "d\000hidden-Kq7"); ("\000", "d") ]);
  Run.register "sql-scram: more than 1 MiB buffered before ReadyForQuery is refused" (fun () ->
    let pad = "x\000" ^ String.make 65532 'y' ^ "\000" in
    Run.eq ~show:Fun.id
      (refused (fun _ send ->
           send 'R' (auth_req 0 "");
           for _ = 1 to 16 do send 'S' pad done;
           (* the fake closes here: a client still waiting for ReadyForQuery gets end of file *)
           raise Exit))
      "startup message too long");
  (* a request refused before any reply: nothing more is written, the text is fixed *)
  let refused_request code rest =
    let wrote = ref true in
    let text = refused (fun ic send -> send 'R' (auth_req code rest); wrote := wrote_after ic) in
    Run.eq ~show:string_of_bool !wrote false;
    text
  in
  Run.register "sql-scram: cleartext is refused and nothing is written after the request" (fun () ->
    Run.eq ~show:Fun.id (refused_request 3 "")
      "server asked for a cleartext password over an unencrypted connection; refused");
  Run.register "sql-scram: SCRAM-SHA-256-PLUS alone is refused" (fun () ->
    Run.eq ~show:Fun.id (refused_request 10 "SCRAM-SHA-256-PLUS\000\000")
      "scram: no supported SASL mechanism (server offers: SCRAM-SHA-256-PLUS)");
  Run.register "sql-scram: Kerberos, crypt, SCM, GSS, SSPI and an unknown code are refused" (fun () ->
    List.iter
      (fun (code, rest, text) -> Run.eq ~show:Fun.id (refused_request code rest) text)
      [ (2, "", "server asked for Kerberos V5 authentication; not supported");
        (4, "ab", "server asked for crypt authentication; not supported");
        (6, "", "server asked for SCM credential authentication; not supported");
        (7, "", "server asked for GSSAPI authentication; not supported");
        (8, "", "server asked for GSSAPI authentication; not supported");
        (9, "", "server asked for SSPI authentication; not supported");
        (42, "", "unsupported authentication request 42") ]);
  Run.register "sql-scram: an ErrorResponse during SASL or after AuthenticationOk keeps its SQLSTATE" (fun () ->
    Run.eq ~show:Fun.id
      (refused (fun ic send ->
           send 'R' (auth_req 10 "SCRAM-SHA-256\000\000");
           ignore (read_msg ic);
           send 'E' (error_body "28P01" "password authentication failed for user \"u\"")))
      "28P01: password authentication failed for user \"u\"";
    Run.eq ~show:Fun.id
      (refused (fun _ send ->
           send 'R' (auth_req 0 "");
           send 'S' "server_version\00017.0\000";
           send 'E' (error_body "3D000" "database \"d\" does not exist")))
      "3D000: database \"d\" does not exist";
    Run.eq ~show:Fun.id
      (refused (fun _ send -> send 'E' (error_body "53300" "sorry, too many clients already")))
      "53300: sorry, too many clients already")

let init_group () =
  Run.register "sql-io: a transaction whose callback returns Error is rolled back and Refused (Rolled-back e)" (fun () ->
    let kept = ref None in
    let seen =
      with_fake (Tag "UPDATE 3") (fun c ->
          (match Q.transaction c (fun inner -> kept := Some inner; Error "no") with
           | Refused (Q.Rolled_back e) -> Run.eq ~show:Fun.id e "no"
           | _ -> failwith "not Refused (Rolled-back e)");
          (* the lent connection is dead after the callback *)
          match !kept with
          | Some inner -> Run.eq (Result.is_error (Q.fetch inner read1 ())) true
          | None -> failwith "callback not run")
    in
    Run.eq ~show:show_seen seen [ 'Q'; 'Q'; 'Q'; 'X' ];
    Run.eq ~show:(String.concat " | ") (List.rev !texts) [ "SET DateStyle = ISO"; "BEGIN"; "ROLLBACK" ]);
  Run.register "sql-io: a pool opens its connections up front and with-conn takes the lent one back" (fun () ->
    with_inject_only @@ fun () ->
    let client, server = fake_pair () in
    let seen = ref [] in
    let th = Thread.create (serve (Tag "UPDATE 3") seen) server in
    Nl_rt_sql_io.inject := Some (client, client);
    let spare = ref None in
    let cleanup () =
      if !Nl_rt_sql_io.inject <> None then begin
        Nl_rt_sql_io.inject := None;
        (match !spare with Some d -> (try Unix.close d with _ -> ()) | None -> (try Unix.close client with _ -> ()))
      end;
      Thread.join th
    in
    Fun.protect ~finally:cleanup (fun () ->
        Eio_main.run (fun env ->
            let net = (Eio.Stdenv.net env :> Nl_rt_eio.net) in
            let cfg = Q.make_config ~host:"nl-fake.invalid" ~port:1 ~user:"u" ~password:(Nl_rt.Secret.of_string "p") ~database:"d" in
            match Q.pool net cfg 1 with
            | Error _ -> failwith "pool over the socketpair failed"
            | Ok p ->
                Fun.protect ~finally:(fun () -> Q.close_pool p) (fun () ->
                Run.eq (!Nl_rt_sql_io.inject = None) true;
                let dead, peer = Unix.socketpair Unix.PF_UNIX Unix.SOCK_STREAM 0 in
                Unix.close peer;
                Nl_rt_sql_io.inject := Some (dead, dead);
                spare := Some dead;
                let kept = ref None in
                let use () = Q.with_conn p (fun c -> kept := Some c; Result.map_error (fun e -> e) (Q.fetch c read1 ())) in
                Run.eq (Result.is_ok (use ())) true;
                (* the lent handle is dead after the callback; the pooled session is lent again *)
                (match !kept with Some c -> Run.eq (Result.is_error (Q.fetch c read1 ())) true | None -> failwith "not lent");
                Run.eq (Result.is_ok (use ())) true;
                Run.eq (!Nl_rt_sql_io.inject <> None) true)));
    (* one startup only: SET DateStyle once, then two fetches *)
    Run.eq (List.length (List.filter (fun t -> t = 'Q') (List.rev !seen))) 1);
  Run.register "sql-io: a transaction whose COMMIT is not answered is Unknown (Tx-failed (Connection _))" (fun () ->
    ignore
      (with_fake Drop_commit (fun c ->
           match Q.transaction c (fun inner -> Ok (Q.exec_count inner update ())) with
           | Unknown (Q.Tx_failed (Q.Connection _)) -> ()
           | Done _ -> failwith "Done"
           | Refused _ -> failwith "Refused"
           | Unknown _ -> failwith "Unknown, not Tx_failed (Connection _)"));
    Run.eq (List.hd !texts) "COMMIT");
  Run.register "sql-io: connect-read-only sets default_transaction_read_only" (fun () ->
    ignore (with_fake ~read_only:true (Tag "UPDATE 3") (fun _ -> ()));
    Run.eq (List.mem "SET default_transaction_read_only = on" !texts) true;
    ignore (with_fake (Tag "UPDATE 3") (fun _ -> ()));
    Run.eq (List.exists (fun t -> String.length t >= 33 && String.sub t 0 33 = "SET default_transaction_read_only") !texts) false);
  init_wire ();
  init_auth ()
