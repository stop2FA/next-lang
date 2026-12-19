(* see nl_rt_mssql.mli *)
module S = Nl_rt.Sql
module C = Nl_rt_tds.Tds_conn
module K = Nl_rt_tds.Tds_tokens
module Ty = Nl_rt_tds.Tds_types
module V = Nl_rt_mssql_values

type tls = Nl_rt_tds.Tds_tls.mode = Off | Login_only | Required | Strict
type trust = Nl_rt_tds.Tds_tls.trust = Ca_bundle | Fingerprint of string | Trust_any

(* the errors live in the pure Nl_rt.Sql, shared with Postgres; re-exported with their constructors *)
type error = Nl_rt.Sql.error = Connection of string | Query of string * string | Decode of Nl_rt.Sql.decode_error

type 'c write_error = 'c Nl_rt.Sql.write_error =
  | Conflict of 'c
  | Check of string
  | Foreign_key of string
  | Not_null of string
  | Failed of error

type 'e tx_error = 'e Nl_rt.Sql.tx_error = Rolled_back of 'e | Tx_failed of error
type 'e pooled = 'e Nl_rt.Sql.pooled = Pool_error of error | Returned of 'e

type config = {
  host : string;
  port : int;
  user : string;
  password : string;
  database : string;
  tls : tls;
  trust : trust;
  app_name : string;
}

let make_config ~host ~port ~user ~password ~database ~tls ~trust =
  { host; port; user; password; database; tls; trust; app_name = "nl" }

(* as Nl_rt_sql.config_of_with, the refusals and their order in Nl_rt.Deploy.check *)
let config_of_with ~getenv ~under_test ~tls ~trust (s : Nl_rt.Deploy.settings) =
  Result.map
    (fun p ->
      make_config ~host:s.host ~port:s.port ~user:s.user ~password:(Nl_rt.Secret.of_string p) ~database:s.database ~tls
        ~trust)
    (Nl_rt.Deploy.check ~getenv ~under_test s)

(* the in-process mark or the inherited NL_TEST_CHILD marker *)
let config_of (_ : Eio_unix.Stdenv.base) ~tls ~trust s =
  config_of_with ~getenv:Sys.getenv_opt ~under_test:(Nl_rt.Deploy.marked ~getenv:Sys.getenv_opt ~in_process:(Nl_rt.under_test ())) ~tls ~trust s

(* one batch after LOGINACK and again after every RESETCONNECTION. The isolation level comes
   first: MS-TDS 2.2.3.1 (Status, RESETCONNECTION) says distributed transactions and isolation levels are not reset,
   so a batch's [set transaction isolation level] would otherwise reach the next borrower *)
let set_batch =
  "SET TRANSACTION ISOLATION LEVEL READ COMMITTED; SET XACT_ABORT ON; SET TEXTSIZE 2147483647; SET ANSI_NULLS ON; \
   SET ANSI_PADDING ON; SET ANSI_WARNINGS ON; SET ARITHABORT ON; SET CONCAT_NULL_YIELDS_NULL ON; \
   SET QUOTED_IDENTIFIER ON; SET NUMERIC_ROUNDABORT OFF"

(* the TDS session and whether its next request must be preceded by [set_batch] (after login and after a reset) *)
type session = { tds : C.session; mutable setup_due : bool }

type tx = { mutable aborted : bool }  (* a server error inside the transaction ended it (XACT_ABORT) *)

type conn = { session : session; mutable closed : bool; mutable busy : bool; tx : tx option }

let broken c = C.broken c.session.tds

(* ---------- errors ---------- *)

let describe = function
  | C.Server m -> V.message (Printf.sprintf "%ld: %s" m.number m.text)
  | C.Transport m | C.Protocol m -> V.message m
  | C.Tls m -> V.message ("tls: " ^ m)

let error_of_msg (m : K.msg) = Query (Int32.to_string m.number, V.message m.text)

let find_sub hay needle =
  let n = String.length needle and h = String.length hay in
  let rec go i = if i + n > h then None else if String.sub hay i n = needle then Some i else go (i + 1) in
  go 0

let has hay needle = find_sub hay needle <> None

(* the name quoted after [key], up to the [close] character *)
let name_after text key close =
  match find_sub text key with
  | None -> None
  | Some i -> (
      let start = i + String.length key in
      match String.index_from_opt text start close with
      | Some j when j > start -> Some (String.sub text start (j - start))
      | _ -> None)

(* the English templates; LOGIN7 pins us_english with INIT_LANG_FATAL (Tds_login7), so a server
   without it refuses the login and these texts are what every accepted session prints *)
let write_error_of_msg conflicts (m : K.msg) =
  let t = m.text in
  let failed = Failed (error_of_msg m) in
  let named key close k = match name_after t key close with Some n -> k n | None -> failed in
  let conflict n = match conflicts n with Some c -> Conflict c | None -> failed in
  match Int32.to_int m.number with
  | 2627 -> named "constraint '" '\'' conflict (* Violation of PRIMARY KEY / UNIQUE KEY constraint 'X' *)
  | 2601 -> named "unique index '" '\'' conflict (* Cannot insert duplicate key row in object 'T' with unique index 'X' *)
  | 547 when has t " CHECK constraint" -> named "constraint \"" '"' (fun n -> Check n)
  (* the kinds include FOREIGN KEY SAME TABLE (a self-referencing key) and SAME TABLE REFERENCE *)
  | 547 when has t " FOREIGN KEY " || has t " REFERENCE constraint" -> named "constraint \"" '"' (fun n -> Foreign_key n)
  | 515 -> named "into column '" '\'' (fun n -> Not_null n) (* Cannot insert the value NULL into column 'C' *)
  | _ -> failed

(* one request's failure: a server error that leaves the session usable, a busy session, or a fatal one (closed) *)
type failure = Server of K.msg | Busy | Fatal of string

let failure c e =
  let f =
    match e with
    | C.Server m when m.cls < 20 -> Server m
    | C.Protocol "busy" -> Busy
    | e ->
        (* class >= 20 ends the session server-side; transport, TLS and framing failures leave it unusable *)
        C.close c.session.tds;
        Fatal (describe e)
  in
  (match (f, c.tx) with (Server _ | Fatal _), Some t -> t.aborted <- true | _ -> ());
  f

let plain_error = function Server m -> error_of_msg m | Busy -> Connection "busy" | Fatal m -> Connection m

(* a cancelled fiber leaves the response unread: the session is not reused *)
let execute s req =
  match C.execute s.tds req with
  | r -> r
  | exception (Eio.Cancel.Cancelled _ as e) ->
      C.close s.tds;
      raise e

(* the setup batch is the request that carries a pending RESETCONNECTION *)
let ensure_setup s =
  if not s.setup_due then Ok ()
  else
    match execute s (`Batch set_batch) with
    | Ok _ ->
        s.setup_due <- false;
        Ok ()
    | Error e ->
        C.close s.tds;
        Error (Connection (V.message ("session setup: " ^ describe e)))

let usable c =
  if c.closed then Error (Connection (if c.tx = None then "closed" else "transaction ended"))
  else if c.busy then Error (Connection "busy")
  else if C.broken c.session.tds then Error (Connection "broken")
  else match c.tx with Some { aborted = true } -> Error (Connection "transaction aborted") | _ -> Ok ()

let with_busy c f =
  c.busy <- true;
  Fun.protect ~finally:(fun () -> c.busy <- false) f

let batch c text = Result.map_error (failure c) (execute c.session (`Batch text))

(* a failed rollback leaves the transaction state unknown: the session is closed *)
let rollback c =
  match Eio.Cancel.protect (fun () -> execute c.session (`Batch "if @@trancount > 0 rollback")) with
  | Ok _ -> Ok ()
  | Error e ->
      C.close c.session.tds;
      Error (Connection (describe e))

(* ---------- parameters ---------- *)

let ( let* ) = Result.bind

(* [q.ptypes] is in the params record's field order (the deriver's); [q.names] in [@p1..] order: matched by name *)
let params (q : _ S.query) p =
  (* a client-side refusal of a parameter is a decode error naming it, as the server's would be *)
  let bad n why = Decode (S.Bad_column (V.message n, V.message why)) in
  let typed =
    List.fold_left
      (fun acc n ->
        let* l = acc in
        match Option.bind q.ptypes (List.assoc_opt n) with
        | Some t -> Ok ((n, t) :: l)
        | None -> Error (bad n "no parameter type"))
      (Ok []) q.names
  in
  let* typed = Result.map List.rev typed in
  (* every type has a wire type before any value is looked at; the first unsupported one (in names order) refuses.
     The @params declaration is Tds_conn's; a test pins it equal to [S.declare_params] of the names-order list *)
  let* typed =
    List.fold_left
      (fun acc (n, t) ->
        let* l = acc in
        match V.tds_type t with Ok tt -> Ok ((n, t, tt) :: l) | Error ty -> Error (bad n ("unsupported type " ^ ty)))
      (Ok []) typed
  in
  let given = q.params p in
  let rec go i acc = function
    | [] -> Ok (List.rev acc)
    | (n, t, tt) :: rest -> (
        match List.assoc_opt n given with
        | None -> Error (Query ("nl/param", V.message ("no value for @" ^ n)))
        | Some v -> (
            match V.encode t v with
            | Ok tv -> go (i + 1) (("@p" ^ string_of_int i, tt, tv) :: acc) rest
            | Error why -> Error (bad n why)))
  in
  go 1 [] (List.rev typed)

let request c (q : _ S.query) ps = Result.map_error (failure c) (execute c.session (`Rpc (q.text, ps)))

let decode (q : _ S.query) (r : C.reply) =
  let names = List.map (fun (col : K.column) -> col.name) r.columns in
  let rec go acc = function
    | [] -> Ok (List.rev acc)
    | vs :: rest -> ( match q.rows (V.row names vs) with Ok x -> go (x :: acc) rest | Error e -> Error e)
  in
  go [] r.rows

(* a read-flat-query's rows, every set's in arrival order, each [Sql.row] built from its own
   set's columns; the first row the decoder refuses is the error *)
let decode_flat (q : _ S.query) (r : C.reply) =
  let rec go acc = function
    | [] -> Ok (List.rev acc)
    | (cols, rs) :: sets ->
        let names = List.map (fun (col : K.column) -> col.name) cols in
        let rec rows acc = function
          | [] -> go acc sets
          | vs :: rest -> ( match q.rows (V.row names vs) with Ok x -> rows (x :: acc) rest | Error e -> Error e)
        in
        rows acc rs
  in
  go [] r.sets

(* ---------- running ---------- *)

let fetch c (q : _ S.query) p =
  match usable c with
  | Error _ as e -> e
  | Ok () ->
      with_busy c (fun () ->
          let* ps = params q p in
          let* () = ensure_setup c.session in
          match request c q ps with
          | Error f -> Error (plain_error f)
          | Ok r when q.kind = `Flat -> Result.map_error (fun e -> Decode e) (decode_flat q r)
          | Ok r when r.result_sets > 1 -> Error (Query ("result-sets", string_of_int r.result_sets))
          | Ok r -> Result.map_error (fun e -> Decode e) (decode q r))

(* nl-sql describe's one entry: a parameterless SQLBatch, its rows as the decoded column texts *)
let describe_rows c text =
  match usable c with
  | Error _ as e -> e
  | Ok () ->
      with_busy c (fun () ->
          let* () = ensure_setup c.session in
          match batch c text with
          | Error f -> Error (plain_error f)
          | Ok r when r.result_sets > 1 -> Error (Query ("result-sets", string_of_int r.result_sets))
          | Ok r ->
              let names = List.map (fun (col : K.column) -> col.name) r.columns in
              Ok (List.map (V.row names) r.rows))

(* one migration file's batch, OUTSIDE any nl transaction wrapper (the migrate CLI wraps a file itself
   through [transaction]); the reply's count is the affected-row count, rows and result sets ignored *)
let exec_batch c text =
  match usable c with
  | Error _ as e -> e
  | Ok () ->
      with_busy c (fun () ->
          let* () = ensure_setup c.session in
          match batch c text with Error f -> Error (plain_error f) | Ok r -> Ok (Option.map Int64.to_int r.count))

let fetch_first c q p = Result.map (function [] -> None | r :: _ -> Some r) (fetch c q p)

let refused_by (q : _ S.query) = function
  | Server m -> Nl_rt.Outcome.Refused (write_error_of_msg q.conflicts m)
  | Busy -> Refused (Failed (Connection "busy"))
  | Fatal m -> Unknown (Failed (Connection m)) (* the request may have run *)

(* [exec] and [exec_count]; [k] classifies a successful reply *)
let write c (q : _ S.query) p k : (_, _) Nl_rt.Outcome.t =
  match usable c with
  | Error e -> Refused (Failed e)
  | Ok () ->
      with_busy c (fun () ->
          match params q p with
          | Error e -> Nl_rt.Outcome.Refused (Failed e)
          | Ok ps -> (
              match ensure_setup c.session with
              | Error e -> Refused (Failed e)
              | Ok () when q.kind = `Batch && c.tx = None -> (
                  (* a batch outside a transaction runs inside one the driver adds, so a mid-batch
                     error (XACT_ABORT) rolls the whole batch back *)
                  match batch c "begin tran" with
                  | Error f -> Refused (Failed (plain_error f))
                  | Ok _ -> (
                      match request c q ps with
                      | Error (Fatal _ as f) -> refused_by q f
                      | Error f ->
                          ignore (rollback c);
                          refused_by q f
                      | Ok r -> (
                          (* the reply is classified before [commit]; a reply the query refuses (a second
                             result set, an output row that does not decode, no row count under [exec_count])
                             is rolled back, so it never took effect *)
                          match k r with
                          | Nl_rt.Outcome.Unknown e -> (
                              match rollback c with
                              | Ok () -> Refused e
                              | Error _ -> Unknown e)
                          | o -> (
                              match batch c "commit" with
                              | Ok _ -> o
                              | Error (Server m) ->
                                  (* a refused commit: the server's state is not ours to assume *)
                                  ignore (rollback c);
                                  Unknown (Failed (error_of_msg m))
                              | Error Busy -> Unknown (Failed (Connection "busy"))
                              | Error (Fatal m) -> Unknown (Failed (Connection m)) (* the commit is in doubt *)))))
              | Ok () -> ( match request c q ps with Error f -> refused_by q f | Ok r -> k r)))

(* a second result set means the text ran more than the query says; the statement ran *)
let rows_of q (r : C.reply) =
  if r.result_sets > 1 then Nl_rt.Outcome.Unknown (Failed (Query ("result-sets", string_of_int r.result_sets)))
  else match decode q r with Ok l -> Done l | Error e -> Unknown (Failed (Decode e))

let exec c q p = write c q p (rows_of q)

(* the count: the last count-bearing DONE / DONEINPROC (Tds_tokens.final_count); never a made-up count *)
let exec_count c q p =
  write c q p (fun r ->
      if r.result_sets > 1 then Nl_rt.Outcome.Unknown (Failed (Query ("result-sets", string_of_int r.result_sets)))
      else
        match r.count with
        | Some n -> Done (Int64.to_int n)
        | None -> Unknown (Failed (Query ("count", "no DONE_COUNT"))))

let transaction c f : (_, _) Nl_rt.Outcome.t =
  match usable c with
  | Error e -> Refused (Tx_failed e)
  | Ok () when c.tx <> None ->
      Refused (Tx_failed (Query ("nl/nested", "transaction inside a transaction: savepoints are not supported")))
  | Ok () ->
      with_busy c (fun () ->
          match ensure_setup c.session with
          | Error e -> Nl_rt.Outcome.Refused (Tx_failed e)
          | Ok () -> (
              (* the ENVCHANGE 8 descriptor is applied by Tds_conn and sent in ALL_HEADERS from here on *)
              match batch c "begin tran" with
              | Error f -> Refused (Tx_failed (plain_error f))
              | Ok _ -> (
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
                      | Ok () -> Refused (Tx_failed (Connection "transaction aborted"))
                      | Error e -> Refused (Tx_failed e))
                  | Ok a -> (
                      inner.closed <- true;
                      match batch c "commit" with
                      | Ok _ -> Done a
                      | Error (Server m) ->
                          ignore (rollback c);
                          Refused (Tx_failed (error_of_msg m))
                      | Error Busy -> Refused (Tx_failed (Connection "busy"))
                      | Error (Fatal m) -> Unknown (Tx_failed (Connection m)) (* the commit is in doubt *))
                  | Error e -> (
                      inner.closed <- true;
                      match rollback c with Ok () -> Refused (Rolled_back e) | Error err -> Refused (Tx_failed err)))))

(* ---------- connections ---------- *)

let close c =
  if not c.closed then begin
    c.closed <- true;
    if c.tx = None then C.close c.session.tds
  end

let client_host () = match Unix.gethostname () with h when h <> "" && String.length h <= 128 -> h | _ -> "nl" | exception _ -> "nl"

let open_conn ~read_only ~sw ~net ~clock transport cfg =
  if cfg.tls = Strict then Error (Connection "TDS 8 strict mode is not supported")
  else
    let login =
      {
        Nl_rt_tds.Tds_login7.hostname = client_host ();
        username = cfg.user;
        password = Nl_rt.Secret.reveal cfg.password;
        appname = cfg.app_name;
        servername = cfg.host;
        database = cfg.database;
        packet_size = 4096;
        read_only_intent = read_only (* fReadOnlyIntent *);
        client_lcid = 0x0409;
      }
    in
    let tcfg = { C.tls = cfg.tls; trust = cfg.trust; login; packet_size = 4096; login_timeout_s = 15.0 } in
    match C.connect ~sw ~net ~clock (transport ()) tcfg with
    | Error e -> Error (Connection (describe e))
    | Ok tds -> (
        let s = { tds; setup_due = true } in
        match ensure_setup s with
        | Ok () -> Ok { session = s; closed = false; busy = false; tx = None }
        | Error e -> Error e)

let connect_via ~read_only sw (net : Nl_rt_eio.net) (clock : Nl_rt_eio.clock) transport cfg =
  open_conn ~read_only ~sw ~net ~clock transport cfg

let net_transport cfg () = C.Net (cfg.host, cfg.port)
let connect sw net clock cfg = connect_via ~read_only:false sw net clock (net_transport cfg) cfg
let connect_read_only sw net clock cfg = connect_via ~read_only:true sw net clock (net_transport cfg) cfg

(* ---------- pools: a slot is a live connection or an empty one that reconnects when next taken ---------- *)

type slot = Live of conn | Empty

type pool = {
  opener : unit -> (conn, error) result;
  sem : Eio.Semaphore.t;
  lock : Eio.Mutex.t;
  mutable free : slot list;
  mutable shut : bool;
}

let pool_via ~read_only sw net clock transport cfg n =
  let opener () = connect_via ~read_only sw net clock transport cfg in
  if n < 1 then Error (Connection "pool size must be at least 1")
  else
    let rec go acc k =
      if k = 0 then Ok acc
      else
        match opener () with
        | Ok c -> go (c :: acc) (k - 1)
        | Error e ->
            List.iter close acc;
            Error e
    in
    Result.map
      (fun cs -> { opener; sem = Eio.Semaphore.make n; lock = Eio.Mutex.create (); free = List.map (fun c -> Live c) cs; shut = false })
      (go [] n)

let pool sw net clock cfg n = pool_via ~read_only:false sw net clock (net_transport cfg) cfg n
let pool_read_only sw net clock cfg n = pool_via ~read_only:true sw net clock (net_transport cfg) cfg n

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
              | [] -> Empty)
        in
        (* what goes back to the free list whatever happens below; [Empty] unless handed back live *)
        let back = ref Empty in
        let put () = Eio.Cancel.protect (fun () -> Eio.Mutex.use_rw ~protect:true p.lock (fun () -> p.free <- !back :: p.free)) in
        Fun.protect ~finally:put (fun () ->
            let got = if p.shut then Error (Connection "pool closed") else match slot with Live c -> Ok c | Empty -> p.opener () in
            match got with
            | Error e ->
                (match slot with Live c -> close c | Empty -> ());
                Error (Pool_error e)
            | Ok c -> (
                let lent = { session = c.session; closed = false; busy = false; tx = None } in
                match f lent with
                | exception e ->
                    let bt = Printexc.get_raw_backtrace () in
                    lent.closed <- true;
                    close c;
                    Printexc.raise_with_backtrace e bt
                | r -> (
                    if lent.closed || C.broken c.session.tds || p.shut then close c
                    else begin
                      (* RESETCONNECTION rides on the next request, which is the setup batch *)
                      C.reset c.session.tds;
                      c.session.setup_due <- true;
                      back := Live c
                    end;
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
