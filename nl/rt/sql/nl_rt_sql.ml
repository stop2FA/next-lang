(* see nl_rt_sql.mli *)

let () = Sys.set_signal Sys.sigpipe Sys.Signal_ignore

module Pg = Nl_rt_sql_io.M
module P = Pg.Prepared

type stmt = { s : P.s; cols : string list }

(* The socket and what lives on it: shared by a connection and its transaction handles. *)
type session = {
  pgx : Pg.t;
  chan : Nl_rt_sql_io.in_channel;  (* this socket's last command tag *)
  stmts : (string, stmt) Hashtbl.t;  (* by query text *)
  mutable next_stmt : int;
  mutable broken : bool;
}

type tx = { mutable aborted : bool }  (* a server error inside the transaction aborted it *)

type conn = {
  session : session;
  mutable closed : bool;
  mutable busy : bool;
  tx : tx option;  (* Some: a transaction's handle *)
}

type config = { host : string; port : int; user : string; password : string; database : string }
(* the errors live in the pure Nl_rt.Sql, shared by both dialects; re-exported with their constructors *)
type error = Nl_rt.Sql.error = Connection of string | Query of string * string | Decode of Nl_rt.Sql.decode_error
type 'c write_error = 'c Nl_rt.Sql.write_error = Conflict of 'c | Check of string | Foreign_key of string | Not_null of string | Failed of error
type 'e tx_error = 'e Nl_rt.Sql.tx_error = Rolled_back of 'e | Tx_failed of error
type 'e pooled = 'e Nl_rt.Sql.pooled = Pool_error of error | Returned of 'e

let make_config ~host ~port ~user ~password ~database = { host; port; user; password; database }

(* the refusals and their order live in Nl_rt.Deploy.check; the password itself never reaches an
   error *)
let config_of_with ~getenv ~under_test (s : Nl_rt.Deploy.settings) =
  Result.map
    (fun p -> make_config ~host:s.host ~port:s.port ~user:s.user ~password:(Nl_rt.Secret.of_string p) ~database:s.database)
    (Nl_rt.Deploy.check ~getenv ~under_test s)

(* the in-process mark or the inherited NL_TEST_CHILD marker *)
let config_of (_ : Eio_unix.Stdenv.base) s =
  config_of_with ~getenv:Sys.getenv_opt ~under_test:(Nl_rt.Deploy.marked ~getenv:Sys.getenv_opt ~in_process:(Nl_rt.under_test ())) s

(* SQLSTATE mapping *)

let error_of_response (r : Pgx.Error_response.t) = Query (r.code, r.message)

let write_error_of_response conflicts (r : Pgx.Error_response.t) =
  let field k = Option.value (List.assoc_opt k r.custom) ~default:"" in
  match r.code with
  | "23505" | "23P01" -> ( match conflicts (field 'n') with Some c -> Conflict c | None -> Failed (error_of_response r))
  | "23514" -> Check (field 'n')
  | "23503" -> Foreign_key (field 'n')
  | "23502" -> Not_null (field 'c')
  | _ -> Failed (error_of_response r)

(* Running pgx: every call in a systhread. A server error leaves the socket in sync (pgx reads to
   ReadyForQuery); anything else is a socket or protocol failure and breaks the connection. *)

type failure = Server of Pgx.Error_response.t | Transport of string

let describe_exn = function
  | End_of_file -> "connection closed by the server"
  | Unix.Unix_error (e, f, _) -> f ^ ": " ^ Unix.error_message e
  | Sys_error m | Failure m -> m
  | e -> Printexc.to_string e

(* a cleanup half (ROLLBACK, closing the socket) runs under [Eio.Cancel.protect]: in a cancelled fiber
   [Eio_unix.run_in_systhread] refuses at submission and the function never runs *)
let protected_systhread ~label f = Eio.Cancel.protect (fun () -> Eio_unix.run_in_systhread ~label f)

let call c f =
  match Eio_unix.run_in_systhread ~label:"nl_rt.sql" f with
  | x -> Ok x
  | exception Pgx.PostgreSQL_Error (_, r) ->
      Option.iter (fun t -> t.aborted <- true) c.tx;
      Error (Server r)
  | exception (Eio.Cancel.Cancelled _ as e) ->
      c.session.broken <- true;
      raise e
  | exception e ->
      c.session.broken <- true;
      Error (Transport (describe_exn e))

(* A cached statement the server no longer has (26000) or can no longer run as planned (0A000, e.g. after
   a schema change): drop it so the next call prepares again; close it first, so the server does not
   keep a dead statement per eviction (Close of a statement the server lacks is no error) *)
let evict c text = function
  | Error (Server (r : Pgx.Error_response.t)) when r.code = "26000" || r.code = "0A000" -> (
      match Hashtbl.find_opt c.session.stmts text with
      | None -> ()
      | Some st ->
          Hashtbl.remove c.session.stmts text;
          ignore (call c (fun () -> P.close st.s)))
  | _ -> ()

let to_error = function Server r -> error_of_response r | Transport m -> Connection m

let usable c =
  if c.closed then Error (Connection (if c.tx = None then "closed" else "transaction ended"))
  else if c.busy then Error (Connection "busy")
  else if c.session.broken then Error (Connection "broken")
  else Ok ()

let with_busy c f =
  c.busy <- true;
  Fun.protect ~finally:(fun () -> c.busy <- false) f

let simple c sql = Result.map_error to_error (call c (fun () -> ignore (Pg.simple_query c.session.pgx sql)))

(* The cached statement for a text, prepared and described on a miss. *)
let prepared c text =
  match Hashtbl.find_opt c.session.stmts text with
  | Some st -> Ok st
  | None -> (
      let name = "nl_" ^ string_of_int c.session.next_stmt in
      c.session.next_stmt <- c.session.next_stmt + 1;
      match
        call c (fun () ->
            let s = P.prepare ~name c.session.pgx ~query:text in
            let _, desc = P.describe s in
            (s, desc))
      with
      | Error _ as e -> e
      | Ok (s, desc) ->
          let cols = match desc with None -> [] | Some ds -> List.map (fun (d : Pgx.Result_desc.t) -> d.name) ds in
          let st = { s; cols } in
          Hashtbl.replace c.session.stmts text st;
          Ok st)

let bind (q : _ Nl_rt.Sql.query) p =
  let given = q.params p in
  let rec go acc = function
    | [] -> Ok (List.rev acc)
    | n :: ns -> (
        match List.assoc_opt n given with
        | Some (Some s) -> go (Pgx.Value.of_string s :: acc) ns
        | Some None -> go (Pgx.Value.null :: acc) ns
        | None -> Error (Query ("nl/param", "no value for @" ^ n)))
  in
  go [] q.names

let rec zip cols vals =
  match (cols, vals) with
  | c :: cs, v :: vs -> (c, Pgx.Value.to_string v) :: zip cs vs
  | [], v :: vs -> ("?column?", Pgx.Value.to_string v) :: zip [] vs
  | _, [] -> []

let decode (q : _ Nl_rt.Sql.query) st rows =
  let rec go acc = function
    | [] -> Ok (List.rev acc)
    | r :: rs -> ( match q.rows (zip st.cols r) with Ok x -> go (x :: acc) rs | Error e -> Error e)
  in
  go [] rows

(* Connections *)

(* the socket's channels after pgx's close attempt. OCaml 5.2 drops a failed
   flush's buffer only on EBADF, EPIPE and ECONNRESET; after any other write error pgx's Terminate stays buffered in
   [oc], and once the fd is closed through [ic] alone, the at_exit flush_all would write it to whatever reused the fd
   number. So while [ic] is open (pgx's close_in never ran) the fd is closed through [oc]: close_out_noerr tries the
   flush, then closes, and a closed channel never flushes again. [ic] is then left alone, since closing it too would
   close that fd number a second time; nothing reads it after close. An injected pair with two fds closes both. Once
   [oc] is closed (a second call) or [ic] is (pgx's close_in ran, the shared fd number may be reused already) nothing
   is closed *)
let close_channel (ch : Nl_rt_sql_io.in_channel) =
  match (Unix.descr_of_out_channel ch.oc, Unix.descr_of_in_channel ch.ic) with
  | fo, fi ->
      close_out_noerr ch.oc;
      if fi <> fo then close_in_noerr ch.ic
  | exception _ -> ()

let open_session cfg =
  match
    Eio_unix.run_in_systhread ~label:"nl_rt.sql connect" (fun () ->
        (* the credentials reach open_connection through this systhread's entry, set and
           removed here, inside the systhread *)
        let password = Nl_rt.Secret.reveal cfg.password in
        match
          Nl_rt_sql_io.with_credentials ~user:cfg.user ~database:cfg.database ~password (fun () ->
              Pg.connect ~ssl:`No ~host:cfg.host ~port:cfg.port ~user:cfg.user ~password ~database:cfg.database ~verbose:0 ())
        with
        | pgx -> (
            (* the channel this systhread's open_connection just made *)
            match Nl_rt_sql_io.take_opened () with Some chan -> (pgx, chan) | None -> (try Pg.close pgx with _ -> ()); failwith "nl_rt.sql: no channel")
        | exception e ->
            (* a refused startup (authentication, protocol) closes the socket it opened *)
            Option.iter close_channel (Nl_rt_sql_io.take_opened ());
            raise e)
  with
  | pgx, chan -> Ok { session = { pgx; chan; stmts = Hashtbl.create 8; next_stmt = 0; broken = false }; closed = false; busy = false; tx = None }
  | exception (Eio.Cancel.Cancelled _ as e) -> raise e
  | exception Pgx.PostgreSQL_Error (_, r) -> Error (Connection (r.code ^ ": " ^ r.message))
  | exception Not_found -> Error (Connection ("host not found: " ^ cfg.host))
  | exception e -> Error (Connection (describe_exn e))

let close c =
  if not c.closed then begin
    c.closed <- true;
    if c.tx = None then begin
      Hashtbl.reset c.session.stmts;
      (try protected_systhread ~label:"nl_rt.sql close" (fun () -> Pg.close c.session.pgx) with _ -> ());
      (* pgx's close flushes Terminate before close_in; on a peer-closed socket the flush raises
         (SIGPIPE ignored, EPIPE) and close_in never runs; ic and oc share one fd; closed through oc *)
      close_channel c.session.chan
    end
  end

(* dates and timestamps come back in ISO form whatever the server's or role's DateStyle *)
let open_conn cfg =
  match open_session cfg with
  | Error _ as e -> e
  | Ok c -> (
      match simple c "SET DateStyle = ISO" with
      | Ok () -> Ok c
      | Error e ->
          close c;
          Error e)

let connect (_ : Nl_rt_eio.net) cfg = open_conn cfg

let open_read_only cfg =
  match open_conn cfg with
  | Error _ as e -> e
  | Ok c -> (
      match simple c "SET default_transaction_read_only = on" with
      | Ok () -> Ok c
      | Error e ->
          close c;
          Error e)

let connect_read_only (_ : Nl_rt_eio.net) cfg = open_read_only cfg

(* Running *)

let fetch c q p =
  match usable c with
  | Error _ as e -> e
  | Ok () ->
      with_busy c (fun () ->
          match bind q p with
          | Error _ as e -> e
          | Ok params -> (
              match prepared c q.text with
              | Error f -> Error (to_error f)
              | Ok st -> (
                  let res = call c (fun () -> P.execute st.s ~params) in
                  evict c q.text res;
                  match res with
                  | Error f -> Error (to_error f)
                  | Ok rows -> Result.map_error (fun e -> Decode e) (decode q st rows))))

let fetch_first c q p = Result.map (function [] -> None | r :: _ -> Some r) (fetch c q p)

(* the statement ran (autocommit: it took effect), so a returning row that fails to decode is [Unknown] *)
let returned = function Ok l -> Nl_rt.Outcome.Done l | Error e -> Unknown (Failed (Decode e))

(* [exec] and [exec_count]: [pre] runs in the systhread right before the execute *)
let write c (q : _ Nl_rt.Sql.query) p ~pre k : (_, _) Nl_rt.Outcome.t =
  match usable c with
  | Error e -> Refused (Failed e)
  | Ok () ->
      with_busy c (fun () ->
          match bind q p with
          | Error e -> Nl_rt.Outcome.Refused (Failed e)
          | Ok params -> (
              match prepared c q.text with
              | Error (Server r) -> Refused (write_error_of_response q.conflicts r)
              | Error (Transport m) -> Refused (Failed (Connection m))
              | Ok st -> (
                  let res =
                    call c (fun () ->
                        pre ();
                        P.execute st.s ~params)
                  in
                  evict c q.text res;
                  match res with
                  | Error (Server r) -> Refused (write_error_of_response q.conflicts r)
                  | Error (Transport m) -> Unknown (Failed (Connection m))
                  | Ok rows -> k st rows)))

let exec c (q : _ Nl_rt.Sql.query) p = write c q p ~pre:ignore (fun st rows -> returned (decode q st rows))

(* only a bare insert/update/delete/merge tag counts; never a fake 0 *)
let count_of_tag tag =
  let digits s = s <> "" && String.for_all (fun ch -> ch >= '0' && ch <= '9') s in
  match String.split_on_char ' ' tag with
  | ("INSERT" | "UPDATE" | "DELETE" | "MERGE") :: (_ :: _ as rest) ->
      let n = List.nth rest (List.length rest - 1) in
      if digits n then int_of_string_opt n else None
  | _ -> None

let last_tag c = c.session.chan.tag

(* the tag is cleared before this execute, so a BEGIN's (or any earlier) tag is never read *)
let exec_count c (q : _ Nl_rt.Sql.query) p =
  let ch = c.session.chan in
  write c q p
    ~pre:(fun () -> ch.tag <- None)
    (fun _ _ ->
      match ch.tag with
      | Some t -> ( match count_of_tag t with Some n -> Nl_rt.Outcome.Done n | None -> Unknown (Failed (Query ("tag", t))))
      | None -> Unknown (Failed (Query ("tag", ""))))

(* one migration file's text as one simple query, OUTSIDE any nl transaction wrapper (the migrate CLI
   wraps a file itself through [transaction]); the tag is cleared first, so an earlier statement's tag is never read *)
let exec_batch c text =
  match usable c with
  | Error e -> Error e
  | Ok () when List.for_all (function Nl_rt.Sql.Op ";" -> true | _ -> false) (Nl_rt.Sql.tokens text) ->
      (* a text of whitespace, comments and [;] only is answered by EmptyQueryResponse, and pgx's
         simple_query returns there without reading the ReadyForQuery after it (the session would be one reply behind):
         refused before anything is sent *)
      Error (Query ("nl/empty", "no statement"))
  | Ok () ->
      with_busy c (fun () ->
          c.session.chan.tag <- None;
          Result.map (fun () -> Option.bind (last_tag c) count_of_tag) (simple c text))

(* A failed ROLLBACK leaves the session in an unknown transaction state: it is not reused. *)
let rollback c =
  match Eio.Cancel.protect (fun () -> simple c "ROLLBACK") with
  | Ok () -> Ok ()
  | Error _ as e ->
      c.session.broken <- true;
      e

let transaction c f : (_, _) Nl_rt.Outcome.t =
  match usable c with
  | Error e -> Refused (Tx_failed e)
  | Ok () when c.tx <> None -> Refused (Tx_failed (Query ("nl/nested", "transaction inside a transaction: savepoints are not supported")))
  | Ok () ->
      with_busy c (fun () ->
          match simple c "BEGIN" with
          | Error e -> Nl_rt.Outcome.Refused (Tx_failed e)
          | Ok () -> (
              let t = { aborted = false } in
              let inner = { session = c.session; closed = false; busy = false; tx = Some t } in
              match f inner with
              | exception e ->
                  let bt = Printexc.get_raw_backtrace () in
                  inner.closed <- true;
                  ignore (rollback c);
                  Printexc.raise_with_backtrace e bt
              | Ok _ when t.aborted -> (
                  inner.closed <- true;
                  match rollback c with
                  | Ok () -> Refused (Tx_failed (Query ("25P02", "the callback returned Ok after a server error aborted the transaction; rolled back")))
                  | Error e -> Refused (Tx_failed e))
              | Ok a -> (
                  inner.closed <- true;
                  match call c (fun () -> ignore (Pg.simple_query c.session.pgx "COMMIT")) with
                  | exception (Eio.Cancel.Cancelled _ as e) ->
                      (* refused at submission: COMMIT was never sent; roll back (protected) and propagate *)
                      let bt = Printexc.get_raw_backtrace () in
                      ignore (rollback c);
                      Printexc.raise_with_backtrace e bt
                  | Ok () -> Done a
                  | Error (Server r) -> Refused (Tx_failed (error_of_response r))
                  | Error (Transport m) -> Unknown (Tx_failed (Connection m)) (* the commit is in doubt *))
              | Error e -> (
                  inner.closed <- true;
                  match rollback c with Ok () -> Refused (Rolled_back e) | Error err -> Refused (Tx_failed err))))

(* Pools: a slot is a live connection or an empty one that reconnects when next taken. *)

type slot = Live of conn | Empty

type pool = {
  cfg : config;
  read_only : bool;
  sem : Eio.Semaphore.t;
  lock : Eio.Mutex.t;
  mutable free : slot list;
  mutable shut : bool;
}

(* a lazy pool starts with every slot [Empty]; [with_conn] connects a slot when it is taken *)
let make_pool ~lazy_ cfg n read_only =
  let open_one () = if read_only then open_read_only cfg else open_conn cfg in
  if n < 1 then Error (Connection "pool size must be at least 1")
  else if lazy_ then
    Ok { cfg; read_only; sem = Eio.Semaphore.make n; lock = Eio.Mutex.create (); free = List.init n (fun _ -> Empty); shut = false }
  else
    let rec go acc k =
      if k = 0 then Ok acc
      else
        match open_one () with
        | Ok c -> go (c :: acc) (k - 1)
        | Error e ->
            List.iter close acc;
            Error e
    in
    Result.map
      (fun cs ->
        { cfg; read_only; sem = Eio.Semaphore.make n; lock = Eio.Mutex.create (); free = List.map (fun c -> Live c) cs; shut = false })
      (go [] n)

let pool (_ : Nl_rt_eio.net) cfg n = make_pool ~lazy_:false cfg n false
let pool_read_only (_ : Nl_rt_eio.net) cfg n = make_pool ~lazy_:false cfg n true
let pool_lazy (_ : Nl_rt_eio.net) cfg n = make_pool ~lazy_:true cfg n false
let pool_read_only_lazy (_ : Nl_rt_eio.net) cfg n = make_pool ~lazy_:true cfg n true

let with_conn p f =
  if p.shut then Error (Pool_error (Connection "pool closed"))
  else begin
    Eio.Semaphore.acquire p.sem;
    Fun.protect ~finally:(fun () -> Eio.Semaphore.release p.sem) (fun () ->
        let slot =
          Eio.Mutex.use_rw ~protect:true p.lock (fun () ->
              match p.free with
              | s :: rest ->
                  p.free <- rest;
                  s
              | [] -> Empty (* not reached while every taken slot goes back (the [finally] below); kept total *))
        in
        (* what goes back to the free list, put there whatever happens below (a callback exception, a
           cancellation), so the list never loses a slot; [Empty] unless the connection is handed back live *)
        let back = ref Empty in
        let put () = Eio.Cancel.protect (fun () -> Eio.Mutex.use_rw ~protect:true p.lock (fun () -> p.free <- !back :: p.free)) in
        Fun.protect ~finally:put (fun () ->
            let got =
              if p.shut then Error (Connection "pool closed")
              else match slot with Live c -> Ok c | Empty -> if p.read_only then open_read_only p.cfg else open_conn p.cfg
            in
            match got with
            | Error e ->
                (match slot with Live c -> close c | Empty -> ());
                Error (Pool_error e)
            | Ok c -> (
                (* a fresh handle over the pooled session, dead after the callback: the caller cannot keep it *)
                let lent = { session = c.session; closed = false; busy = false; tx = None } in
                match f lent with
                | exception e ->
                    let bt = Printexc.get_raw_backtrace () in
                    lent.closed <- true;
                    close c;
                    Printexc.raise_with_backtrace e bt
                | r -> (
                    if lent.closed || c.session.broken || p.shut then close c else back := Live c;
                    lent.closed <- true;
                    match r with Ok a -> Ok a | Error e -> Error (Returned e)))))
  end

let close_pool p =
  p.shut <- true;
  let idle =
    Eio.Mutex.use_rw ~protect:true p.lock (fun () ->
        let l = p.free in
        p.free <- List.map (fun _ -> Empty) l;
        l)
  in
  List.iter (function Live c -> close c | Empty -> ()) idle
