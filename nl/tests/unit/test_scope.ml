(* nl scope: the snapshot over a fixture program that
   exercises every category, pinned as exact JSON and text; determinism (twice, reversed order, a
   duplicate FILE); a file that does not type; of_json refusals and round-trip; Consume_lint.summary.
   The fixtures are Source overlays on fixed relative paths, so no temp path reaches a pin. *)

let init () = ()

module Scope = Nl.Scope

let show s = s
let show_list l = "[" ^ String.concat "; " l ^ "]"

let nli = {|(type handle opaque (shim "Fx_stub.handle") sendable (audit "an immutable token"))
(type ticket opaque once (shim "Fx_stub.ticket"))
(type shut opaque)
(type ajar opaque)
(type (gate s) opaque)
(val get-page : (-> string string) (shim "Cohttp_stub.get"))
(val native-only : (-> int int) (shim "Fx_stub.native") (target ocaml))
(val charge : (-> (~quota : Quota.t) string (result string string)) (shim "Fx_stub.charge") (paid 2))
(val purge : (Sql.query unit unit (Sql.write Sql.any-conflict)) (shim "Fx_stub.purge") (countable))
(val swing : (-> (gate shut) (gate ajar)) (shim "Fx_stub.swing"))
(val shut-gate : (gate shut) (shim "Fx_stub.shut_gate"))
|}

let a = {|(import F (ocaml "f.nli"))

(type order-in (record (id : int)) (derive sql-params))

(type count-out (record (n : int)) (derive sql-row))

(val delete-order : (Sql.query order-in unit (Sql.write Sql.any-conflict))
  (Sql.write-query "delete from orders where id = @id" order-in-to-sql Sql.no-rows Sql.any-conflict-of-sql))

(val count-orders : (Sql.query order-in count-out Sql.read)
  (Sql.read-query "select count(*) as n from orders where id = @id" order-in-to-sql count-out-of-sql))

(val ms-delete : (Mssql.query order-in unit (Sql.write Sql.any-conflict))
  (Mssql.write-query "delete from dbo.orders where id = @id" order-in-to-sql order-in-sql-types Sql.no-rows Sql.any-conflict-of-sql))

(val ms-count : (Mssql.query order-in count-out Sql.read)
  (Mssql.read-query "select count(*) as n from dbo.orders where id = @id" order-in-to-sql order-in-sql-types count-out-of-sql))

(val deployments : Deploy.table
  (Deploy.table
    ~dev:(Deploy.dev-settings ~host:"localhost" ~port:5432 ~database:"x_dev" ~user:"x" ~password_env:"X_DEV")
    ~test:(Deploy.test-settings ~host:"localhost" ~port:5432 ~database:"x_test" ~user:"x" ~password_env:"X_TEST")
    ~staging:Deploy.no-staging
    ~prod:(Deploy.prod-settings ~host:"db.example.invalid" ~port:5432 ~database:"x" ~user:"x" ~password_env:"X_PROD")))

(fn purge-orders ((env : Eio.env) (cfg : Sql.config)) : int
  (match (Sql.connect (Eio.Stdenv.net env) cfg)
    ((Ok c)
     (let ((r (Sql.exec-count c F.purge ())))
       (do (Sql.close c) (match r ((Outcome.Done n) n) (_ 0)))))
    ((Error _) 0)))

(fn main ((env : Eio.env)) : unit
  (match (Deploy.select env deployments)
    ((Ok _) ())
    ((Error _) ())))

(type msg (| (Got int)))

(fn ask ((r : Ui.request)) : (Ui.fx msg)
  (Ui.fetch 1 r (lambda ((k : int) (o : (Outcome.t Ui.response Ui.error))) (Got k))))

(fn token-of ((s : string)) : string (lint-allow secret-literal "a test key")
  (Secret.reveal (Secret.of-string "k")))

(val cache : (mutex (Bounded.Cache.t string string))
  (Mutex.new (lambda ((_ : unit)) (Bounded.Cache.make ~cap:8 ()))))

(fn cached ((k : string)) : int
  (Mutex.with_lock cache (lambda (c) (Bounded.Cache.length c))))

(type closed (| Closed))
(type opened (| Opened))
(type (door s) (record (name : string)))

(fn open-door ((d : (door closed))) : (door opened) {name (. d name)})

(fn swing-it ((g : (F.gate F.shut))) : (F.gate F.ajar) (F.swing g))

(type stub (lint-allow unrefined-int "a fixture") (record (count : int (lint-allow unrefined-int "the field"))))

(fn native ((n : int)) : int (F.native-only n))

(fn spin ((n : int)) : int (partial "loops until n is zero") (if (= n 0) 0 (spin (- n 1))))

(fn half ((n : int)) : int (do (assume (> n 0)) (/ n 2)))

(test "half of four" (= (half 4) 2))

(test-io "nothing" (lambda ((env : Eio.env)) (= 1 1)))

(property "half is small" ((n Gen.small-int)) (<= (half (+ (Int.abs n) 1)) (+ (Int.abs n) 1)))
|}

let b = {|(fn twice ((n : int)) : int (* 2 n))

(test "twice" (= (twice 2) 4))
|}

(* a type error: [untyped], nothing else *)
let bad = {|(fn oops ((n : int)) : string n)

(test "never counted" true)
|}

(* the module and functor walk, state through growing_container and Bounded.Cache.t,
   provenance_nli, a user .nli shim to a _with entry point under connections, an inline-record field
   allow, a same-file once type, and a local module named like the file (C.light) *)
let gnli = {|(val launder : (-> Req.text string) (shim "G_stub.launder") (audit "trimmed only"))
(val my-config : (-> (~under_test : bool) Eio.env Sql.config) (shim "Nl_rt_sql.config_of_with"))
|}

let c = {|(import G (ocaml "g.nli"))

(type tok once (record (id : int)))

(type ev (| (Hit (record (n : int (lint-allow unrefined-int "an inline field")))) Miss))

(val tbl : (Hashtbl.t string int) (lint-allow unbounded-global-table "a fixture") (Hashtbl.create 8))

(val bc : (Bounded.Cache.t string string) (Bounded.Cache.make ~cap:8 ()))

(module Q
  (val purge-all : (Sql.query unit unit (Sql.write Sql.any-conflict))
    (Sql.write-query "delete from orders" Sql.no-params Sql.no-rows Sql.any-conflict-of-sql))
  (val gate : (mutex int) (Mutex.new (lambda ((_ : unit)) 0)))
  (test "in a module" true))

(sig S (val k : int))

(functor F ((X : S))
  (val held : (atomic int) (Atomic.make X.k))
  (test "in a functor" true))

(fn clean ((t : Req.text)) : string (G.launder t))

(fn cfg ((env : Eio.env)) : Sql.config (G.my-config ~under_test:false env))

(type off (| Off))
(type on (| On))
(type (lamp s) (record (name : string)))

(module C
  (fn light ((l : (lamp off))) : (lamp on) {name (. l name)}))
|}

(* a melange file using a (target melange) prelude item *)
let m = {|(fn where ((env : Ui.env)) : Req.text (Ui.hash env))
|}

(* a user .nli shim straight to a runtime connector outside Lint.connect_targets
   shows under shim_net_heuristic (the Unix.open_connection, Tds_conn, Nl_rt_tds and Pgx markers; the Pgx marker also names an
   admitted wrapper path such as Mylib.Pgx.connect, while the exact driver heads are refused by the shim check) *)
let hnli = {|(val pg-open : (-> string int) (shim "Unix.open_connection"))
(val pg-wrap : (-> string int) (shim "Mylib.Pgx.connect"))
(val tds-open : (-> string int) (shim "Tds_conn.connect"))
(val tds-rt : (-> string int) (shim "Nl_rt_tds.connect"))
(val pure : (-> string int) (shim "H_stub.length"))
|}

let d = {|(import H (ocaml "h.nli"))

(fn port ((s : string)) : int (H.pg-open s))
|}

let fixture =
  [ ("scope-fixture/h.nli", hnli); ("scope-fixture/d.nl", d); ("scope-fixture/f.nli", nli); ("scope-fixture/a.nl", a); ("scope-fixture/b.nl", b); ("scope-fixture/bad.nl", bad);
    ("scope-fixture/g.nli", gnli); ("scope-fixture/c.nl", c); ("scope-fixture/m.nl", m) ]

let with_fixture f =
  List.iter (fun (p, s) -> Nl.Source.set_overlay p s) fixture;
  Fun.protect ~finally:(fun () -> List.iter (fun (p, _) -> Nl.Source.remove_overlay p) fixture) f

(* each FILE as the CLI analyses it: read through Source, library defaults *)
let analyse p = (p, Nl.Driver.analyse ~target:Nl.Target.Ocaml ~file:p (Nl.Driver.read_bytes p))
let snap paths = Scope.snapshot ~target:Nl.Target.Ocaml (List.map analyse paths)
let json paths = Scope.to_string_json (snap paths)

let expected_json =
  {|{"scope":1,"files":["scope-fixture/a.nl","scope-fixture/b.nl"],"target":"ocaml","untyped":[],"imports":{"modules":["scope-fixture/f.nli"],"items":11,"shims":["scope-fixture/f.nli:charge","scope-fixture/f.nli:get-page","scope-fixture/f.nli:handle","scope-fixture/f.nli:native-only","scope-fixture/f.nli:purge","scope-fixture/f.nli:shut-gate","scope-fixture/f.nli:swing","scope-fixture/f.nli:ticket"],"targets":["scope-fixture/f.nli:native-only"],"audited":["scope-fixture/f.nli:handle"],"paid":["scope-fixture/f.nli:charge"],"catch":[],"countable":["scope-fixture/f.nli:purge"],"target_bound":{"ocaml":["Deploy.select","scope-fixture/f.nli:native-only"],"melange":[]}},"sql":{"pg":{"read":1,"write":1,"read_vals":["scope-fixture/a.nl:count-orders"],"write_vals":["scope-fixture/a.nl:delete-order"],"exec":0,"exec_count":1,"fetch":0,"transaction":0,"generated":["scope-fixture/f.nli:purge"]},"mssql":{"read":1,"write":1,"batch":0,"read_vals":["scope-fixture/a.nl:ms-count"],"write_vals":["scope-fixture/a.nl:ms-delete"],"exec":0,"exec_count":0,"fetch":0,"transaction":0,"generated":[]},"queries":{"scope-fixture/a.nl:count-orders":{"dialect":["pg"],"policy":[],"reads":[],"writes":[],"check":["no-policy"]},"scope-fixture/a.nl:delete-order":{"dialect":["pg"],"policy":[],"reads":[],"writes":[],"check":["no-policy"]},"scope-fixture/a.nl:ms-count":{"dialect":["mssql"],"policy":[],"reads":["orders.id"],"writes":[],"check":["no-policy"]},"scope-fixture/a.nl:ms-delete":{"dialect":["mssql"],"policy":[],"reads":["orders.id"],"writes":["orders delete *"],"check":["no-policy"]}},"routes":{},"unrouted":["scope-fixture/a.nl:count-orders","scope-fixture/a.nl:delete-order","scope-fixture/a.nl:ms-count","scope-fixture/a.nl:ms-delete"]},"connections":{"Deploy.select":1,"Sql.connect":1},"network":{"Eio.Net.listen":0,"Eio.Net.accept":0,"Eio.Net.connect":0,"Ui.fetch":1,"Ui.load":0,"Web.serve":0,"Web.serve-flow":0,"Web.serve-stdio":0,"https_clients":0,"https_sends":0,"https_test_clients":0,"https_with_quota":0,"shim_net_heuristic":["scope-fixture/f.nli:get-page"]},"routes":{"names":[],"methods":{"Get":0,"Head":0,"Post":0,"Put":0,"Patch":0,"Delete":0}},"secrets":{"Secret.of-string":1,"Secret.of-env?":0,"Secret.reveal":1},"state":{"vals":["scope-fixture/a.nl:cache"],"makers":{"Bounded.Cache.make":1,"Bounded.Queue.make":0,"Eio.Flight.make":0,"Eio.Disk.make":0,"Eio.Semaphore.make":0,"Mutex.new":1,"Atomic.make":0,"Lazy.cell":0,"Hashtbl.create":0,"Stream.make":0,"Quota.make":0},"locks":1,"flights":0},"typestate":{"once":["scope-fixture/f.nli:ticket"],"tracked":["scope-fixture/a.nl:door","scope-fixture/f.nli:gate"],"transitions":["scope-fixture/a.nl:open-door","scope-fixture/a.nl:swing-it","scope-fixture/f.nli:swing"]},"allows":{"names":{"secret-literal":["scope-fixture/a.nl:token-of"],"unrefined-int":["scope-fixture/a.nl:stub","scope-fixture/a.nl:stub.count"]},"reasons":["scope-fixture/a.nl:stub unrefined-int: a fixture","scope-fixture/a.nl:stub.count unrefined-int: the field","scope-fixture/a.nl:token-of secret-literal: a test key"],"total":3},"trust":{"assumed":1,"nli_refined":2,"partial":1,"unsafe_sendable":0,"audited":1,"lint_allowed":3,"provenance":1,"paid":1,"partial_fns":["scope-fixture/a.nl:spin"],"provenance_items":{"Secret.reveal":1},"provenance_nli":[],"sql_items":[]},"tests":{"test":2,"test_io":1,"property":1,"example":0,"fns":11,"contracted":0,"refined_types":0}}|}

let expected_text =
  {|files: scope-fixture/a.nl, scope-fixture/b.nl
target: ocaml
imports.modules scope-fixture/f.nli
imports.items: 11
imports.shims scope-fixture/f.nli:charge
imports.shims scope-fixture/f.nli:get-page
imports.shims scope-fixture/f.nli:handle
imports.shims scope-fixture/f.nli:native-only
imports.shims scope-fixture/f.nli:purge
imports.shims scope-fixture/f.nli:shut-gate
imports.shims scope-fixture/f.nli:swing
imports.shims scope-fixture/f.nli:ticket
imports.targets scope-fixture/f.nli:native-only
imports.audited scope-fixture/f.nli:handle
imports.paid scope-fixture/f.nli:charge
imports.countable scope-fixture/f.nli:purge
imports.target_bound.ocaml Deploy.select
imports.target_bound.ocaml scope-fixture/f.nli:native-only
sql.pg.read: 1
sql.pg.write: 1
sql.pg.read_vals scope-fixture/a.nl:count-orders
sql.pg.write_vals scope-fixture/a.nl:delete-order
sql.pg.exec_count: 1
sql.pg.generated scope-fixture/f.nli:purge
sql.mssql.read: 1
sql.mssql.write: 1
sql.mssql.read_vals scope-fixture/a.nl:ms-count
sql.mssql.write_vals scope-fixture/a.nl:ms-delete
sql.queries.scope-fixture/a.nl:count-orders.dialect pg
sql.queries.scope-fixture/a.nl:count-orders.check no-policy
sql.queries.scope-fixture/a.nl:delete-order.dialect pg
sql.queries.scope-fixture/a.nl:delete-order.check no-policy
sql.queries.scope-fixture/a.nl:ms-count.dialect mssql
sql.queries.scope-fixture/a.nl:ms-count.reads orders.id
sql.queries.scope-fixture/a.nl:ms-count.check no-policy
sql.queries.scope-fixture/a.nl:ms-delete.dialect mssql
sql.queries.scope-fixture/a.nl:ms-delete.reads orders.id
sql.queries.scope-fixture/a.nl:ms-delete.writes orders delete *
sql.queries.scope-fixture/a.nl:ms-delete.check no-policy
sql.unrouted scope-fixture/a.nl:count-orders
sql.unrouted scope-fixture/a.nl:delete-order
sql.unrouted scope-fixture/a.nl:ms-count
sql.unrouted scope-fixture/a.nl:ms-delete
connections.Deploy.select: 1
connections.Sql.connect: 1
network.Ui.fetch: 1
network.shim_net_heuristic scope-fixture/f.nli:get-page
secrets.Secret.of-string: 1
secrets.Secret.reveal: 1
state.vals scope-fixture/a.nl:cache
state.makers.Bounded.Cache.make: 1
state.makers.Mutex.new: 1
state.locks: 1
typestate.once scope-fixture/f.nli:ticket
typestate.tracked scope-fixture/a.nl:door
typestate.tracked scope-fixture/f.nli:gate
typestate.transitions scope-fixture/a.nl:open-door
typestate.transitions scope-fixture/a.nl:swing-it
typestate.transitions scope-fixture/f.nli:swing
allows.names.secret-literal scope-fixture/a.nl:token-of
allows.names.unrefined-int scope-fixture/a.nl:stub
allows.names.unrefined-int scope-fixture/a.nl:stub.count
allows.reasons scope-fixture/a.nl:stub unrefined-int: a fixture
allows.reasons scope-fixture/a.nl:stub.count unrefined-int: the field
allows.reasons scope-fixture/a.nl:token-of secret-literal: a test key
allows.total: 3
trust.assumed: 1
trust.nli_refined: 2
trust.partial: 1
trust.audited: 1
trust.lint_allowed: 3
trust.provenance: 1
trust.paid: 1
trust.partial_fns scope-fixture/a.nl:spin
trust.provenance_items.Secret.reveal: 1
tests.test: 2
tests.test_io: 1
tests.property: 1
tests.fns: 11
|}
let () =
  Run.register "scope: the fixture's snapshot, exact JSON" (fun () ->
      with_fixture (fun () ->
          let (_, an) as pa = analyse "scope-fixture/a.nl" in
          Run.eq ~show:show_list (List.map Nl.Diag.code an.diags) [];
          Run.eq ~show (Scope.to_string_json (Scope.snapshot ~target:Nl.Target.Ocaml [ pa; analyse "scope-fixture/b.nl" ])) expected_json));
  Run.register "scope: the fixture's snapshot, text" (fun () ->
      with_fixture (fun () -> Run.eq ~show (Scope.to_text (snap [ "scope-fixture/a.nl"; "scope-fixture/b.nl" ])) expected_text))

let () =
  Run.register "scope: deterministic, order independent, a duplicate FILE counted once" (fun () ->
      with_fixture (fun () ->
          let once = json [ "scope-fixture/a.nl"; "scope-fixture/b.nl" ] in
          Run.eq ~show (json [ "scope-fixture/a.nl"; "scope-fixture/b.nl" ]) once;
          Run.eq ~show (json [ "scope-fixture/b.nl"; "scope-fixture/a.nl" ]) once;
          (* a lexically equal spelling is the same FILE, analysed twice, counted once *)
          Run.eq ~show (json [ "./scope-fixture/a.nl"; "scope-fixture/b.nl"; "scope-fixture/a.nl"; "scope-fixture//b.nl" ]) once;
          Run.eq ~show:show_list (Scope.files (snap [ "./scope-fixture/a.nl"; "scope-fixture/a.nl" ])) [ "scope-fixture/a.nl" ]));
  Run.register "scope: a file that does not type is untyped and contributes nothing else" (fun () ->
      with_fixture (fun () ->
          let (_, an) = analyse "scope-fixture/bad.nl" in
          Run.eq ~show:string_of_bool (an.tast = None) true;
          let both = snap [ "scope-fixture/bad.nl"; "scope-fixture/b.nl" ] and alone = snap [ "scope-fixture/b.nl" ] in
          Run.eq ~show:show_list (Scope.files both) [ "scope-fixture/b.nl"; "scope-fixture/bad.nl" ];
          Run.eq ~show:show_list (Scope.untyped both) [ "scope-fixture/bad.nl" ];
          Run.eq ~show:show_list (Scope.untyped alone) [];
          let trust t = Yojson.Safe.to_string (Option.get (List.assoc_opt "trust" (match Scope.to_json t with `Assoc l -> l | _ -> []))) in
          Run.eq ~show (trust both) (trust alone);
          Run.eq ~show:string_of_bool (Scope.body both = Scope.body alone) true;
          (* the text form names it first *)
          Run.eq ~show (List.hd (String.split_on_char '\n' (Scope.to_text both))) "untyped: scope-fixture/bad.nl"));
  Run.register "scope: an empty file set and an empty program" (fun () ->
      Run.eq ~show (Scope.to_text (Scope.snapshot ~target:Nl.Target.Melange [])) "files:\ntarget: melange\n";
      let t = Scope.snapshot ~target:Nl.Target.Ocaml [ ("e.nl", Nl.Driver.analyse ~file:"e.nl" "(fn f ((x : int)) : int x)\n") ] in
      Run.eq ~show (Scope.to_text t) "files: e.nl\ntarget: ocaml\ntests.fns: 1\n");
  Run.register "scope: of_json refuses what is not a scope 1 snapshot of the target, and round-trips" (fun () ->
      let err = function Ok _ -> "ok" | Error m -> m in
      let refused = "not an nl scope snapshot (scope 1)" in
      Run.eq ~show (err (Scope.of_json (`List []))) refused;
      Run.eq ~show (err (Scope.of_json (Yojson.Safe.from_string {|{"scope":2,"files":[],"target":"ocaml","untyped":[]}|}))) refused;
      Run.eq ~show (err (Scope.of_json (Yojson.Safe.from_string {|{"scope_delta":1}|}))) refused;
      Run.eq ~show (err (Scope.of_json (Yojson.Safe.from_string {|{"scope":1,"files":[1],"target":"ocaml","untyped":[]}|}))) refused;
      Run.eq ~show (err (Scope.of_json (Yojson.Safe.from_string {|{"scope":1,"files":[],"target":"web","untyped":[]}|}))) refused;
      Run.eq ~show (err (Scope.of_json (Yojson.Safe.from_string {|{"scope":1,"files":[],"target":"ocaml","untyped":[],"sql":"x"}|}))) refused;
      let mel = Scope.snapshot ~target:Nl.Target.Melange [] in
      Run.eq ~show (err (Scope.of_json ~target:Nl.Target.Ocaml (Scope.to_json mel))) "was taken for target melange";
      Run.eq ~show (err (Scope.of_json ~target:Nl.Target.Melange (Scope.to_json mel))) "ok";
      (* a missing category, or one of another shape, is refused *)
      let drop k = function `Assoc l -> `Assoc (List.filter (fun (k', _) -> k' <> k) l) | j -> j in
      let set k v = function `Assoc l -> `Assoc (List.map (fun (k', x) -> if k' = k then (k', v) else (k', x)) l) | j -> j in
      Run.eq ~show (err (Scope.of_json (drop "routes" (Scope.to_json mel)))) refused;
      Run.eq ~show (err (Scope.of_json (set "routes" (`Assoc [ ("names", `List []) ]) (Scope.to_json mel)))) refused;
      Run.eq ~show (err (Scope.of_json (drop "secrets" (Scope.to_json mel)))) refused;
      (* a network object without its Web server keys or its https_ keys, whole or in part, is refused *)
      let net f = function `Assoc l -> `Assoc (List.map (fun (k, x) -> if k = "network" then (k, (match x with `Assoc n -> `Assoc (f n) | x -> x)) else (k, x)) l) | j -> j in
      Run.eq ~show (err (Scope.of_json (net (List.filter (fun (k, _) -> not (String.starts_with ~prefix:"Web." k))) (Scope.to_json mel)))) refused;
      Run.eq ~show (err (Scope.of_json (net (List.filter (fun (k, _) -> k <> "Web.serve-flow")) (Scope.to_json mel)))) refused;
      Run.eq ~show (err (Scope.of_json (net (List.filter (fun (k, _) -> not (String.starts_with ~prefix:"https_" k))) (Scope.to_json mel)))) refused;
      Run.eq ~show (err (Scope.of_json (net (List.filter (fun (k, _) -> k <> "https_sends")) (Scope.to_json mel)))) refused;
      with_fixture (fun () ->
          let t = snap [ "scope-fixture/a.nl"; "scope-fixture/b.nl"; "scope-fixture/bad.nl" ] in
          Run.eq ~show:string_of_bool (Scope.of_json (Scope.to_json t) = Ok t) true;
          Run.eq ~show:string_of_bool (Scope.of_json (Yojson.Safe.from_string (Scope.to_string_json t)) = Ok t) true));
  Run.register "scope: Consume_lint.summary, transitions by declaration and by use" (fun () ->
      with_fixture (fun () ->
          let (_, an) = analyse "scope-fixture/a.nl" in
          let s = Nl.Consume_lint.summary (Option.get an.tast) in
          Run.eq ~show:show_list (List.map (fun (p : Nl.Ty.path) -> String.concat "." (p.modpath @ [ p.name ])) s.tracked) [ "door"; "F.gate" ];
          (* open-door and swing-it by declaration, the .nli's swing by use *)
          Run.eq ~show:show_list s.transitions [ "F.swing"; "open-door"; "swing-it" ];
          let (_, bn) = analyse "scope-fixture/b.nl" in
          let s = Nl.Consume_lint.summary (Option.get bn.tast) in
          Run.eq ~show:show_list (List.map (fun (p : Nl.Ty.path) -> p.name) s.tracked @ s.transitions) []))

(* ---------- the logic-bearing paths, each pinned ---------- *)

let expected_c = {|{"scope":1,"files":["scope-fixture/c.nl"],"target":"ocaml","untyped":[],"imports":{"modules":["scope-fixture/g.nli"],"items":2,"shims":["scope-fixture/g.nli:launder","scope-fixture/g.nli:my-config"],"targets":[],"audited":["scope-fixture/g.nli:launder"],"paid":[],"catch":[],"countable":[],"target_bound":{"ocaml":[],"melange":[]}},"sql":{"pg":{"read":0,"write":1,"read_vals":[],"write_vals":["scope-fixture/c.nl:Q.purge-all"],"exec":0,"exec_count":0,"fetch":0,"transaction":0,"generated":[]},"mssql":{"read":0,"write":0,"batch":0,"read_vals":[],"write_vals":[],"exec":0,"exec_count":0,"fetch":0,"transaction":0,"generated":[]},"queries":{"scope-fixture/c.nl:Q.purge-all":{"dialect":["pg"],"policy":[],"reads":[],"writes":[],"check":["no-policy"]}},"routes":{},"unrouted":["scope-fixture/c.nl:Q.purge-all"]},"connections":{"scope-fixture/g.nli:my-config":1},"network":{"Eio.Net.listen":0,"Eio.Net.accept":0,"Eio.Net.connect":0,"Ui.fetch":0,"Ui.load":0,"Web.serve":0,"Web.serve-flow":0,"Web.serve-stdio":0,"https_clients":0,"https_sends":0,"https_test_clients":0,"https_with_quota":0,"shim_net_heuristic":[]},"routes":{"names":[],"methods":{"Get":0,"Head":0,"Post":0,"Put":0,"Patch":0,"Delete":0}},"secrets":{"Secret.of-string":0,"Secret.of-env?":0,"Secret.reveal":0},"state":{"vals":["scope-fixture/c.nl:F.held","scope-fixture/c.nl:Q.gate","scope-fixture/c.nl:bc","scope-fixture/c.nl:tbl"],"makers":{"Bounded.Cache.make":1,"Bounded.Queue.make":0,"Eio.Flight.make":0,"Eio.Disk.make":0,"Eio.Semaphore.make":0,"Mutex.new":1,"Atomic.make":1,"Lazy.cell":0,"Hashtbl.create":1,"Stream.make":0,"Quota.make":0},"locks":0,"flights":0},"typestate":{"once":["scope-fixture/c.nl:tok"],"tracked":["scope-fixture/c.nl:lamp"],"transitions":["scope-fixture/c.nl:C.light"]},"allows":{"names":{"unbounded-global-table":["scope-fixture/c.nl:tbl"],"unrefined-int":["scope-fixture/c.nl:ev.n"]},"reasons":["scope-fixture/c.nl:ev.n unrefined-int: an inline field","scope-fixture/c.nl:tbl unbounded-global-table: a fixture"],"total":2},"trust":{"assumed":0,"nli_refined":2,"partial":0,"unsafe_sendable":0,"audited":0,"lint_allowed":1,"provenance":1,"partial_fns":[],"provenance_items":{},"provenance_nli":["scope-fixture/g.nli:launder"],"sql_items":[]},"tests":{"test":2,"test_io":0,"property":0,"example":0,"fns":3,"contracted":0,"refined_types":0}}|}

let expected_m = {|{"scope":1,"files":["scope-fixture/m.nl"],"target":"melange","untyped":[],"imports":{"modules":[],"items":0,"shims":[],"targets":[],"audited":[],"paid":[],"catch":[],"countable":[],"target_bound":{"ocaml":[],"melange":["Ui.hash"]}},"sql":{"pg":{"read":0,"write":0,"read_vals":[],"write_vals":[],"exec":0,"exec_count":0,"fetch":0,"transaction":0,"generated":[]},"mssql":{"read":0,"write":0,"batch":0,"read_vals":[],"write_vals":[],"exec":0,"exec_count":0,"fetch":0,"transaction":0,"generated":[]},"queries":{},"routes":{},"unrouted":[]},"connections":{},"network":{"Eio.Net.listen":0,"Eio.Net.accept":0,"Eio.Net.connect":0,"Ui.fetch":0,"Ui.load":0,"Web.serve":0,"Web.serve-flow":0,"Web.serve-stdio":0,"https_clients":0,"https_sends":0,"https_test_clients":0,"https_with_quota":0,"shim_net_heuristic":[]},"routes":{"names":[],"methods":{"Get":0,"Head":0,"Post":0,"Put":0,"Patch":0,"Delete":0}},"secrets":{"Secret.of-string":0,"Secret.of-env?":0,"Secret.reveal":0},"state":{"vals":[],"makers":{"Bounded.Cache.make":0,"Bounded.Queue.make":0,"Eio.Flight.make":0,"Eio.Disk.make":0,"Eio.Semaphore.make":0,"Mutex.new":0,"Atomic.make":0,"Lazy.cell":0,"Hashtbl.create":0,"Stream.make":0,"Quota.make":0},"locks":0,"flights":0},"typestate":{"once":[],"tracked":[],"transitions":[]},"allows":{"names":{},"reasons":[],"total":0},"trust":{"assumed":0,"nli_refined":0,"partial":0,"unsafe_sendable":0,"audited":0,"lint_allowed":0,"provenance":0,"partial_fns":[],"provenance_items":{},"provenance_nli":[],"sql_items":[]},"tests":{"test":0,"test_io":0,"property":0,"example":0,"fns":1,"contracted":0,"refined_types":0}}|}

let () =
  Run.register "scope: modules, functors, state, provenance_nli, a _with shim, field allows, once" (fun () ->
      with_fixture (fun () ->
          let (_, cn) = analyse "scope-fixture/c.nl" in
          Run.eq ~show:show_list (List.map Nl.Diag.code cn.diags) [ "lint/unused-allow" ];
          Run.eq ~show (json [ "scope-fixture/c.nl" ]) expected_c;
          (* a local module named like the file keeps its name *)
          Run.eq ~show:show_list (Nl.Consume_lint.summary (Option.get cn.tast)).transitions [ "C.light" ]));
  Run.register "scope: target_bound.melange under --target melange" (fun () ->
      with_fixture (fun () ->
          let p = "scope-fixture/m.nl" in
          let an = Nl.Driver.analyse ~target:Nl.Target.Melange ~file:p (Nl.Driver.read_bytes p) in
          (* a warning only (the once root is never consumed): the file types *)
          Run.eq ~show:show_list (List.map Nl.Diag.code an.diags) [ "once/dropped" ];
          Run.eq ~show (Scope.to_string_json (Scope.snapshot ~target:Nl.Target.Melange [ (p, an) ])) expected_m))

let () =
  Run.register "scope: a user .nli shim to a connector outside connect_targets is under shim_net_heuristic" (fun () ->
      with_fixture (fun () ->
          let (_, dn) = analyse "scope-fixture/d.nl" in
          Run.eq ~show:show_list (List.map Nl.Diag.code (List.filter Nl.Diag.is_error dn.diags)) [];
          let j = Scope.to_json (snap [ "scope-fixture/d.nl" ]) in
          let at path = List.fold_left (fun j k -> match j with `Assoc l -> Option.value (List.assoc_opt k l) ~default:`Null | _ -> `Null) j path in
          Run.eq ~show (Yojson.Safe.to_string (at [ "network"; "shim_net_heuristic" ]))
            {|["scope-fixture/h.nli:pg-open","scope-fixture/h.nli:pg-wrap","scope-fixture/h.nli:tds-open","scope-fixture/h.nli:tds-rt"]|}))

(* ---------- of_json checks the body's shape ---------- *)

let () =
  Run.register "scope: of_json refuses a body not of the schema's shape" (fun () ->
      let refused = "not an nl scope snapshot (scope 1)" in
      let err = function Ok _ -> "ok" | Error m -> m in
      let empty = Scope.to_string_json (Scope.snapshot ~target:Nl.Target.Ocaml []) in
      let edit f = match Yojson.Safe.from_string empty with `Assoc l -> `Assoc (f l) | j -> j in
      let set k v l = List.map (fun (k', x) -> if k' = k then (k, v) else (k', x)) l in
      let sub k f l = List.map (fun (k', x) -> if k' = k then (k, match x with `Assoc m -> `Assoc (f m) | x -> x) else (k', x)) l in
      Run.eq ~show (err (Scope.of_json (Yojson.Safe.from_string empty))) "ok";
      (* a category with a body of the wrong shape, an unknown top-level key *)
      Run.eq ~show (err (Scope.of_json (Yojson.Safe.from_string {|{"scope":1,"files":[],"target":"ocaml","untyped":[],"sql":{"pg":5}}|}))) refused;
      Run.eq ~show (err (Scope.of_json (Yojson.Safe.from_string {|{"scope":1,"files":[],"target":"ocaml","untyped":[],"foo":{}}|}))) refused;
      (* an unknown category, a missing one, categories out of order *)
      Run.eq ~show (err (Scope.of_json (edit (fun l -> l @ [ ("routes", `Assoc []) ])))) refused;
      Run.eq ~show (err (Scope.of_json (edit (List.filter (fun (k, _) -> k <> "imports"))))) refused;
      let move_tests l = match List.partition (fun (k, _) -> k = "tests") l with [ t ], h1 :: h2 :: h3 :: h4 :: rest -> h1 :: h2 :: h3 :: h4 :: t :: rest | _ -> l in
      Run.eq ~show (err (Scope.of_json (edit move_tests))) refused;
      (* a wrong leaf kind: a list for a count, a count for a list, an object for a count *)
      Run.eq ~show (err (Scope.of_json (edit (sub "state" (set "locks" (`List [])))))) refused;
      Run.eq ~show (err (Scope.of_json (edit (sub "state" (set "vals" (`Int 0)))))) refused;
      Run.eq ~show (err (Scope.of_json (edit (sub "tests" (set "test" (`Assoc [])))))) refused;
      (* a fixed object with an unknown key, or a missing one *)
      Run.eq ~show (err (Scope.of_json (edit (sub "network" (fun m -> m @ [ ("Eio.Net.bind", `Int 0) ]))))) refused;
      Run.eq ~show (err (Scope.of_json (edit (sub "secrets" (List.filter (fun (k, _) -> k <> "Secret.reveal")))))) refused;
      (* dynamic objects: counts under connections, lists under allows.names *)
      Run.eq ~show (err (Scope.of_json (edit (set "connections" (`Assoc [ ("Sql.connect", `Int 2) ]))))) "ok";
      Run.eq ~show (err (Scope.of_json (edit (set "connections" (`Assoc [ ("Sql.connect", `List []) ]))))) refused;
      Run.eq ~show (err (Scope.of_json (edit (sub "allows" (set "names" (`Assoc [ ("x", `List [ `String "a.nl:f" ]) ])))))) "ok";
      Run.eq ~show (err (Scope.of_json (edit (sub "allows" (set "names" (`Assoc [ ("x", `Int 1) ])))))) refused;
      (* trust.paid: absent at 0, or present after provenance; nowhere else *)
      let paid_after k m = List.concat_map (fun (k', x) -> if k' = k then [ (k', x); ("paid", `Int 1) ] else [ (k', x) ]) m in
      Run.eq ~show (err (Scope.of_json (edit (sub "trust" (paid_after "provenance"))))) "ok";
      Run.eq ~show (err (Scope.of_json (edit (sub "trust" (paid_after "assumed"))))) refused;
      (* trust.paid and trust.nli_catch, absent or present, in every combination; nli_catch only after provenance and
         paid; imports.catch is always present *)
      let drop_catch = sub "imports" (List.filter (fun (k, _) -> k <> "catch")) in
      let after k extra m = List.concat_map (fun (k', x) -> if k' = k then (k', x) :: List.map (fun e -> (e, `Int 1)) extra else [ (k', x) ]) m in
      List.iter
        (fun extra ->
          Run.eq ~show (err (Scope.of_json (edit (sub "trust" (after "provenance" extra))))) "ok";
          Run.eq ~show (err (Scope.of_json (edit (fun l -> drop_catch (sub "trust" (after "provenance" extra) l))))) refused)
        [ []; [ "paid" ]; [ "nli_catch" ]; [ "paid"; "nli_catch" ] ];
      Run.eq ~show (err (Scope.of_json (edit (sub "trust" (after "provenance" [ "nli_catch"; "paid" ]))))) refused;
      Run.eq ~show (err (Scope.of_json (edit (sub "trust" (after "assumed" [ "nli_catch" ]))))) refused;
      Run.eq ~show (err (Scope.of_json (edit (sub "imports" (set "catch" (`Int 0)))))) refused;
      (* list leaves, files and untyped strictly sorted and distinct (a delta's lists stay sorted) *)
      let strs l = `List (List.map (fun s -> `String s) l) in
      Run.eq ~show (err (Scope.of_json (edit (sub "sql" (sub "pg" (set "write_vals" (strs [ "a.nl:a"; "z.nl:b" ]))))))) "ok";
      Run.eq ~show (err (Scope.of_json (edit (sub "sql" (sub "pg" (set "write_vals" (strs [ "z.nl:b"; "a.nl:a" ]))))))) refused;
      Run.eq ~show (err (Scope.of_json (edit (sub "state" (set "vals" (strs [ "x"; "x" ])))))) refused;
      Run.eq ~show (err (Scope.of_json (edit (sub "allows" (set "names" (`Assoc [ ("x", strs [ "b.nl:f"; "a.nl:f" ]) ])))))) refused;
      Run.eq ~show (err (Scope.of_json (edit (set "files" (strs [ "a.nl"; "b.nl" ]))))) "ok";
      Run.eq ~show (err (Scope.of_json (edit (set "files" (strs [ "b.nl"; "a.nl" ]))))) refused;
      Run.eq ~show (err (Scope.of_json (edit (set "files" (strs [ "a.nl"; "a.nl" ]))))) refused;
      Run.eq ~show (err (Scope.of_json (edit (set "untyped" (strs [ "b.nl"; "a.nl" ]))))) refused;
      (* every untyped FILE is one of files *)
      Run.eq ~show (err (Scope.of_json (edit (set "untyped" (strs [ "x.nl" ]))))) refused;
      Run.eq ~show (err (Scope.of_json (edit (fun l -> set "untyped" (strs [ "x.nl" ]) (set "files" (strs [ "w.nl" ]) l))))) refused;
      Run.eq ~show (err (Scope.of_json (edit (fun l -> set "untyped" (strs [ "x.nl" ]) (set "files" (strs [ "w.nl"; "x.nl" ]) l))))) "ok")

(* ---------- the delta ---------- *)

let expected_delta = {|{"scope_delta":1,"base_files":["scope-fixture/a.nl","scope-fixture/b.nl"],"files":["scope-fixture/b.nl","scope-fixture/c.nl"],"untyped":{"base":[],"now":[]},"imports":{"modules":{"added":["scope-fixture/g.nli"],"removed":["scope-fixture/f.nli"]},"items":{"before":11,"after":2},"shims":{"added":["scope-fixture/g.nli:launder","scope-fixture/g.nli:my-config"],"removed":["scope-fixture/f.nli:charge","scope-fixture/f.nli:get-page","scope-fixture/f.nli:handle","scope-fixture/f.nli:native-only","scope-fixture/f.nli:purge","scope-fixture/f.nli:shut-gate","scope-fixture/f.nli:swing","scope-fixture/f.nli:ticket"]},"targets":{"added":[],"removed":["scope-fixture/f.nli:native-only"]},"audited":{"added":["scope-fixture/g.nli:launder"],"removed":["scope-fixture/f.nli:handle"]},"paid":{"added":[],"removed":["scope-fixture/f.nli:charge"]},"countable":{"added":[],"removed":["scope-fixture/f.nli:purge"]},"target_bound":{"ocaml":{"added":[],"removed":["Deploy.select","scope-fixture/f.nli:native-only"]}}},"sql":{"pg":{"read":{"before":1,"after":0},"read_vals":{"added":[],"removed":["scope-fixture/a.nl:count-orders"]},"write_vals":{"added":["scope-fixture/c.nl:Q.purge-all"],"removed":["scope-fixture/a.nl:delete-order"]},"exec_count":{"before":1,"after":0},"generated":{"added":[],"removed":["scope-fixture/f.nli:purge"]}},"mssql":{"read":{"before":1,"after":0},"write":{"before":1,"after":0},"read_vals":{"added":[],"removed":["scope-fixture/a.nl:ms-count"]},"write_vals":{"added":[],"removed":["scope-fixture/a.nl:ms-delete"]}},"queries":{"scope-fixture/a.nl:count-orders":{"dialect":{"added":[],"removed":["pg"]},"check":{"added":[],"removed":["no-policy"]}},"scope-fixture/a.nl:delete-order":{"dialect":{"added":[],"removed":["pg"]},"check":{"added":[],"removed":["no-policy"]}},"scope-fixture/a.nl:ms-count":{"dialect":{"added":[],"removed":["mssql"]},"reads":{"added":[],"removed":["orders.id"]},"check":{"added":[],"removed":["no-policy"]}},"scope-fixture/a.nl:ms-delete":{"dialect":{"added":[],"removed":["mssql"]},"reads":{"added":[],"removed":["orders.id"]},"writes":{"added":[],"removed":["orders delete *"]},"check":{"added":[],"removed":["no-policy"]}},"scope-fixture/c.nl:Q.purge-all":{"dialect":{"added":["pg"],"removed":[]},"check":{"added":["no-policy"],"removed":[]}}},"unrouted":{"added":["scope-fixture/c.nl:Q.purge-all"],"removed":["scope-fixture/a.nl:count-orders","scope-fixture/a.nl:delete-order","scope-fixture/a.nl:ms-count","scope-fixture/a.nl:ms-delete"]}},"connections":{"Deploy.select":{"before":1,"after":0},"Sql.connect":{"before":1,"after":0},"scope-fixture/g.nli:my-config":{"before":0,"after":1}},"network":{"Ui.fetch":{"before":1,"after":0},"shim_net_heuristic":{"added":[],"removed":["scope-fixture/f.nli:get-page"]}},"secrets":{"Secret.of-string":{"before":1,"after":0},"Secret.reveal":{"before":1,"after":0}},"state":{"vals":{"added":["scope-fixture/c.nl:F.held","scope-fixture/c.nl:Q.gate","scope-fixture/c.nl:bc","scope-fixture/c.nl:tbl"],"removed":["scope-fixture/a.nl:cache"]},"makers":{"Atomic.make":{"before":0,"after":1},"Hashtbl.create":{"before":0,"after":1}},"locks":{"before":1,"after":0}},"typestate":{"once":{"added":["scope-fixture/c.nl:tok"],"removed":["scope-fixture/f.nli:ticket"]},"tracked":{"added":["scope-fixture/c.nl:lamp"],"removed":["scope-fixture/a.nl:door","scope-fixture/f.nli:gate"]},"transitions":{"added":["scope-fixture/c.nl:C.light"],"removed":["scope-fixture/a.nl:open-door","scope-fixture/a.nl:swing-it","scope-fixture/f.nli:swing"]}},"allows":{"names":{"secret-literal":{"added":[],"removed":["scope-fixture/a.nl:token-of"]},"unbounded-global-table":{"added":["scope-fixture/c.nl:tbl"],"removed":[]},"unrefined-int":{"added":["scope-fixture/c.nl:ev.n"],"removed":["scope-fixture/a.nl:stub","scope-fixture/a.nl:stub.count"]}},"reasons":{"added":["scope-fixture/c.nl:ev.n unrefined-int: an inline field","scope-fixture/c.nl:tbl unbounded-global-table: a fixture"],"removed":["scope-fixture/a.nl:stub unrefined-int: a fixture","scope-fixture/a.nl:stub.count unrefined-int: the field","scope-fixture/a.nl:token-of secret-literal: a test key"]},"total":{"before":3,"after":2}},"trust":{"assumed":{"before":1,"after":0},"partial":{"before":1,"after":0},"audited":{"before":1,"after":0},"lint_allowed":{"before":3,"after":1},"paid":{"before":1,"after":0},"partial_fns":{"added":[],"removed":["scope-fixture/a.nl:spin"]},"provenance_items":{"Secret.reveal":{"before":1,"after":0}},"provenance_nli":{"added":["scope-fixture/g.nli:launder"],"removed":[]}},"tests":{"test":{"before":2,"after":3},"test_io":{"before":1,"after":0},"property":{"before":1,"after":0},"fns":{"before":11,"after":4}}}|}

let expected_delta_text = {|base_files: scope-fixture/a.nl, scope-fixture/b.nl
files: scope-fixture/a.nl
  tests.test 2 -> 1
  tests.fns 11 -> 10
|}

let delta_json ~base now = Scope.delta_to_string_json (Scope.delta ~base now)

let () =
  Run.register "scope: delta, exact JSON (a file only in the base, a file only in the current set)" (fun () ->
      with_fixture (fun () ->
          (* a.nl only in the base: its names removed, its counts before; c.nl only now: added, after *)
          Run.eq ~show (delta_json ~base:(snap [ "scope-fixture/a.nl"; "scope-fixture/b.nl" ]) (snap [ "scope-fixture/b.nl"; "scope-fixture/c.nl" ])) expected_delta));
  Run.register "scope: delta, omitted when equal, text form, the reverse direction" (fun () ->
      with_fixture (fun () ->
          let ab = snap [ "scope-fixture/a.nl"; "scope-fixture/b.nl" ] and a = snap [ "scope-fixture/a.nl" ] in
          (* nothing changed: only the header *)
          Run.eq ~show (delta_json ~base:ab ab)
            {|{"scope_delta":1,"base_files":["scope-fixture/a.nl","scope-fixture/b.nl"],"files":["scope-fixture/a.nl","scope-fixture/b.nl"],"untyped":{"base":[],"now":[]}}|};
          Run.eq ~show (Scope.delta_to_text (Scope.delta ~base:ab a)) expected_delta_text;
          (* reversed: added and removed swap, before and after swap *)
          let rec swap = function
            | Scope.Counted (x, y) -> Scope.Counted (y, x)
            | Listed (ad, r) -> Listed (r, ad)
            | Nested l -> Nested (List.map (fun (k, v) -> (k, swap v)) l)
          in
          let bc = snap [ "scope-fixture/b.nl"; "scope-fixture/c.nl" ] in
          let fwd = Scope.delta ~base:ab bc and back = Scope.delta ~base:bc ab in
          Run.eq ~show:string_of_bool (List.map (fun (k, v) -> (k, swap v)) fwd.changes = back.changes) true;
          Run.eq ~show (Scope.delta_to_text back |> String.split_on_char '\n' |> List.filter (fun l -> String.length l > 0 && l.[0] = '+') |> List.hd)
            "+ imports.modules scope-fixture/f.nli"));
  Run.register "scope: delta, a dynamic key on one side reads as 0, a list as []" (fun () ->
      with_fixture (fun () ->
          let d = Scope.delta ~base:(snap [ "scope-fixture/b.nl" ]) (snap [ "scope-fixture/a.nl"; "scope-fixture/b.nl" ]) in
          let j = Scope.delta_to_json d in
          let at path = List.fold_left (fun j k -> match j with `Assoc l -> Option.value (List.assoc_opt k l) ~default:`Null | _ -> `Null) j path in
          let s path = Yojson.Safe.to_string (at path) in
          Run.eq ~show (s [ "connections"; "Sql.connect" ]) {|{"before":0,"after":1}|};
          Run.eq ~show (s [ "allows"; "names"; "unrefined-int" ]) {|{"added":["scope-fixture/a.nl:stub","scope-fixture/a.nl:stub.count"],"removed":[]}|};
          Run.eq ~show (s [ "trust"; "paid" ]) {|{"before":0,"after":1}|};
          (* unchanged leaves and objects are absent *)
          Run.eq ~show (s [ "sql"; "pg"; "exec" ]) "null";
          Run.eq ~show (s [ "imports"; "target_bound"; "melange" ]) "null"));
  Run.register "scope: delta, untyped on both sides" (fun () ->
      with_fixture (fun () ->
          let bb = snap [ "scope-fixture/bad.nl"; "scope-fixture/b.nl" ] and b = snap [ "scope-fixture/b.nl" ] in
          Run.eq ~show (delta_json ~base:bb bb)
            {|{"scope_delta":1,"base_files":["scope-fixture/b.nl","scope-fixture/bad.nl"],"files":["scope-fixture/b.nl","scope-fixture/bad.nl"],"untyped":{"base":["scope-fixture/bad.nl"],"now":["scope-fixture/bad.nl"]}}|};
          (* an untyped file contributes nothing, so becoming untyped changes no count *)
          Run.eq ~show (delta_json ~base:b bb)
            {|{"scope_delta":1,"base_files":["scope-fixture/b.nl"],"files":["scope-fixture/b.nl","scope-fixture/bad.nl"],"untyped":{"base":[],"now":["scope-fixture/bad.nl"]}}|};
          Run.eq ~show (Scope.delta_to_text (Scope.delta ~base:bb b))
            "untyped.base: scope-fixture/bad.nl\nbase_files: scope-fixture/b.nl, scope-fixture/bad.nl\nfiles: scope-fixture/b.nl\n";
          Run.eq ~show (Scope.delta_to_text (Scope.delta ~base:b bb))
            "untyped: scope-fixture/bad.nl\nbase_files: scope-fixture/b.nl\nfiles: scope-fixture/b.nl, scope-fixture/bad.nl\n"));
  Run.register "scope: delta JSON shape: header keys, then only before/after and added/removed leaves" (fun () ->
      with_fixture (fun () ->
          let j =
            Yojson.Safe.from_string
              (delta_json ~base:(snap [ "scope-fixture/a.nl"; "scope-fixture/b.nl" ]) (snap [ "scope-fixture/b.nl"; "scope-fixture/c.nl"; "scope-fixture/bad.nl" ]))
          in
          let keys = match j with `Assoc l -> List.map fst l | _ -> [] in
          Run.eq ~show:show_list (List.filteri (fun i _ -> i < 4) keys) [ "scope_delta"; "base_files"; "files"; "untyped" ];
          (* the categories that remain are in schema order *)
          let schema = List.map fst (Scope.body (Scope.snapshot ~target:Nl.Target.Ocaml [])) in
          let cats = List.filteri (fun i _ -> i >= 4) keys in
          Run.eq ~show:show_list (List.filter (fun k -> List.mem k cats) schema) cats;
          let rec leaves (j : Yojson.Safe.t) =
            match j with
            | `Assoc [ ("before", `Int x); ("after", `Int y) ] -> x <> y
            | `Assoc [ ("added", `List a); ("removed", `List r) ] -> a <> [] || r <> []
            | `Assoc (_ :: _ as l) -> List.for_all (fun (_, v) -> leaves v) l
            | _ -> false
          in
          Run.eq ~show:string_of_bool (List.for_all (fun (k, v) -> List.mem k [ "scope_delta"; "base_files"; "files"; "untyped" ] || leaves v) (match j with `Assoc l -> l | _ -> [])) true))

(* ---------- catch rows in the scope summary ---------- *)

let catch_fixture =
  [ ( "scope-catch/k.nli",
      {|(val getenv : (-> string (result string (| Not_found))) (shim "Sys.getenv") (catch Not_found))
(val find-opt : (-> string (option string)) (shim "Fx_stub.find") (catch))
(val parse : (-> string (result int string)) (shim "Fx_stub.parse") (catch string))
(val plain : (-> int int) (shim "Fx_stub.plain"))
|} );
    ("scope-catch/k.nl", {|(import K (ocaml "k.nli"))
(fn env ((s : string)) : (result string (| Not_found)) (K.getenv s))
|}) ]

let () =
  Run.register "scope: imports.catch names every catch item, trust.nli_catch counts them, after paid" (fun () ->
      List.iter (fun (p, s) -> Nl.Source.set_overlay p s) catch_fixture;
      Fun.protect ~finally:(fun () -> List.iter (fun (p, _) -> Nl.Source.remove_overlay p) catch_fixture) (fun () ->
          let j = Scope.to_json (snap [ "scope-catch/k.nl" ]) in
          let at path = List.fold_left (fun j k -> match j with `Assoc l -> Option.value (List.assoc_opt k l) ~default:`Null | _ -> `Null) j path in
          let keys path = match at path with `Assoc l -> List.map fst l | _ -> [] in
          Run.eq ~show (Yojson.Safe.to_string (at [ "imports"; "catch" ]))
            {|["scope-catch/k.nli:find-opt","scope-catch/k.nli:getenv","scope-catch/k.nli:parse"]|};
          Run.eq ~show (Yojson.Safe.to_string (at [ "trust"; "nli_catch" ])) "3";
          Run.eq ~show:show_list (keys [ "imports" ])
            [ "modules"; "items"; "shims"; "targets"; "audited"; "paid"; "catch"; "countable"; "target_bound" ];
          (* the snapshot reads back *)
          Run.eq ~show:string_of_bool (Result.is_ok (Scope.of_json j)) true));
  Run.register "scope: delta merges both key lists in schema order: paid in the base, nli_catch in the current tree" (fun () ->
      let empty = Scope.to_string_json (Scope.snapshot ~target:Nl.Target.Ocaml []) in
      let edit f = match Yojson.Safe.from_string empty with `Assoc l -> `Assoc (f l) | j -> j in
      let sub k f l = List.map (fun (k', x) -> if k' = k then (k, match x with `Assoc m -> `Assoc (f m) | x -> x) else (k', x)) l in
      let after extra = sub "trust" (List.concat_map (fun (k, x) -> if k = "provenance" then (k, x) :: extra else [ (k, x) ])) in
      let snapshot j = match Scope.of_json j with Ok t -> t | Error m -> failwith m in
      let base = snapshot (edit (after [ ("paid", `Int 1) ])) in
      let now =
        snapshot (edit (fun l -> sub "imports" (List.map (fun (k, x) -> if k = "catch" then (k, `List [ `String "k.nli:f" ]) else (k, x))) (after [ ("nli_catch", `Int 2) ] l)))
      in
      Run.eq ~show (delta_json ~base now)
        {|{"scope_delta":1,"base_files":[],"files":[],"untyped":{"base":[],"now":[]},"imports":{"catch":{"added":["k.nli:f"],"removed":[]}},"trust":{"paid":{"before":1,"after":0},"nli_catch":{"before":0,"after":2}}}|};
      (* and the reverse direction keeps the same schema order *)
      Run.eq ~show (delta_json ~base:now base)
        {|{"scope_delta":1,"base_files":[],"files":[],"untyped":{"base":[],"now":[]},"imports":{"catch":{"added":[],"removed":["k.nli:f"]}},"trust":{"paid":{"before":0,"after":1},"nli_catch":{"before":2,"after":0}}}|})

(* tests.example counts (example ..) forms from the core AST (a test named like one is
   a test) *)
let () =
  Run.register "scope: tests.example" (fun () ->
      let src = "(fn f ((x : int)) : int x)\n(example (= (f 1) 1))\n(test \"example T:9:9\" true)\n(module M (example (= (+ 1 1) 2)))\n" in
      let t = Scope.snapshot ~target:Nl.Target.Ocaml [ ("e.nl", Nl.Driver.analyse ~file:"e.nl" src) ] in
      let tests = match Scope.to_json t with `Assoc l -> Yojson.Safe.to_string (List.assoc "tests" l) | _ -> "" in
      Run.eq ~show tests {|{"test":1,"test_io":0,"property":0,"example":2,"fns":1,"contracted":0,"refined_types":0}|};
      Run.contains (Scope.to_text t) "tests.example: 2\n");
  (* a read-batch-query is a read; sql.mssql.read counts it as read_vals lists it *)
  Run.register "scope: sql.mssql.read counts Mssql.read-batch-query" (fun () ->
      let src =
        "(type one-row (record (one : int)) (derive sql-row))\n\
         (val a : (Mssql.query unit one-row Sql.read) (Mssql.read-query \"select 1 as one\" Sql.no-params [] one-row-of-sql))\n\
         (val b : (Mssql.query unit one-row Sql.read) (Mssql.read-batch-query \"declare @n int = 1; select @n as one\" Sql.no-params [] one-row-of-sql))\n"
      in
      let t = Scope.snapshot ~target:Nl.Target.Ocaml [ ("r.nl", Nl.Driver.analyse ~file:"r.nl" src) ] in
      let text = Scope.to_text t in
      Run.contains text "sql.mssql.read: 2\n";
      Run.contains text "sql.mssql.read_vals r.nl:b\n");
  (* a read-flat-query is a read too *)
  Run.register "scope: sql.mssql.read counts Mssql.read-flat-query" (fun () ->
      let src =
        "(type one-row (record (one : int)) (derive sql-row))\n\
         (val f : (Mssql.query unit one-row Sql.read) (Mssql.read-flat-query \"select 1 as one; select 2 as one\" Sql.no-params [] one-row-of-sql))\n"
      in
      let t = Scope.snapshot ~target:Nl.Target.Ocaml [ ("r.nl", Nl.Driver.analyse ~file:"r.nl" src) ] in
      let text = Scope.to_text t in
      Run.contains text "sql.mssql.read: 1\n";
      Run.contains text "sql.mssql.read_vals r.nl:f\n");
  Run.register "scope: a base without tests.example, or with a tests key outside the schema, is refused" (fun () ->
      let err = function Ok _ -> "ok" | Error m -> m in
      let mel = Scope.snapshot ~target:Nl.Target.Melange [] in
      let tests f = function `Assoc l -> `Assoc (List.map (fun (k, x) -> if k = "tests" then (k, (match x with `Assoc n -> `Assoc (f n) | x -> x)) else (k, x)) l) | j -> j in
      let without ks = tests (List.filter (fun (k, _) -> not (List.mem k ks))) (Scope.to_json mel) in
      let with_extra = tests (List.concat_map (fun (k, x) -> if k = "example" then [ (k, x); ("extra", `Int 3) ] else [ (k, x) ])) (Scope.to_json mel) in
      Run.eq ~show (err (Scope.of_json (without [ "example" ]))) "not an nl scope snapshot (scope 1)";
      Run.eq ~show (err (Scope.of_json with_extra)) "not an nl scope snapshot (scope 1)")

let () =
  Run.register "scope: allows.reasons lists each lint-allow with its code and reason" (fun () ->
      let snap src = Scope.snapshot ~target:Nl.Target.Ocaml [ ("r.nl", Nl.Driver.analyse ~file:"r.nl" src) ] in
      let field k = function `Assoc l -> List.assoc k l | _ -> `Null in
      let reasons t = Yojson.Safe.to_string (field "reasons" (field "allows" (Scope.to_json t))) in
      let src r = Printf.sprintf "(type stub (lint-allow unrefined-int \"%s\") (record (count : int (lint-allow unrefined-int \"the field\"))))\n" r in
      let base = snap (src "a fixture") and now = snap (src "a fixture, renamed") in
      Run.eq ~show:Fun.id (reasons base) {|["r.nl:stub unrefined-int: a fixture","r.nl:stub.count unrefined-int: the field"]|};
      Run.contains (Scope.to_text base) "allows.reasons r.nl:stub unrefined-int: a fixture\n";
      Run.eq ~show:Fun.id
        (Scope.delta_to_string_json (Scope.delta ~base now))
        {|{"scope_delta":1,"base_files":["r.nl"],"files":["r.nl"],"untyped":{"base":[],"now":[]},"allows":{"reasons":{"added":["r.nl:stub unrefined-int: a fixture, renamed"],"removed":["r.nl:stub unrefined-int: a fixture"]}}}|};
      let drop = function
        | `Assoc l -> `Assoc (List.map (fun (k, x) -> if k = "allows" then (k, match x with `Assoc n -> `Assoc (List.remove_assoc "reasons" n) | x -> x) else (k, x)) l)
        | j -> j
      in
      Run.eq ~show (match Scope.of_json (drop (Scope.to_json (Scope.snapshot ~target:Nl.Target.Ocaml []))) with Ok _ -> "ok" | Error m -> m)
        "not an nl scope snapshot (scope 1)")

(* three client heads under https_clients, Test.install under https_test_clients, install and
   trust-of-env under connections, get-url? under trust.provenance_items *)
let () =
  Run.register "scope: Https clock and net heads, connections and Https.get-url?" (fun () ->
      let src =
        "(fn tile ((s : string)) : (option Https.request) (Https.get-url? s))\n\
         (fn a ((env : Eio.env)) : bool (Result.is_ok (Https.install env)))\n\
         (fn b ((env : Eio.env)) : bool (match (Https.trust-of-env env) ((Ok t) (let ((c (Https.client (Eio.Stdenv.net env) (Eio.Stdenv.clock env) t))) true)) ((Error _) false)))\n\
         (fn n ((env : Eio.env)) : bool (Result.is_ok (Https.client-of-net (Eio.Stdenv.net env))))\n\
         (fn d ((u : unit)) : unit (Https.Test.install (lambda ((r : Web.request)) (Web.empty 204))))\n"
      in
      let an = Nl.Driver.analyse ~file:"h.nl" src in
      Run.eq ~show:show_list (List.map Nl.Diag.code (List.filter Nl.Diag.is_error an.diags)) [];
      let t = Scope.snapshot ~target:Nl.Target.Ocaml [ ("h.nl", an) ] in
      let field k = function `Assoc l -> List.assoc k l | _ -> `Null in
      let j = Scope.to_json t in
      let net = match field "network" j with `Assoc l -> List.filter (fun (k, _) -> String.starts_with ~prefix:"https_" k) l | _ -> [] in
      Run.eq ~show (Yojson.Safe.to_string (`Assoc net)) {|{"https_clients":2,"https_sends":0,"https_test_clients":1,"https_with_quota":0}|};
      Run.eq ~show (Yojson.Safe.to_string (field "provenance_items" (field "trust" j))) {|{"Https.get-url?":1}|};
      Run.eq ~show (Yojson.Safe.to_string (field "connections" j)) {|{"Https.install":1,"Https.trust-of-env":1}|})

(* the Https sites under network, and Https.origin-of-config? under trust.provenance_items *)
let () =
  Run.register "scope: network.https_* and trust.provenance_items.Https.origin-of-config?" (fun () ->
      let src =
        "(val api : Https.origin (Https.with-quota (Https.origin \"https://api.example.com\") (Quota.make ~limit:3) 1))\n\
         (fn tile-host ((s : string)) : (option Https.origin) (Https.origin-of-config? s))\n\
         (fn call ((c : Https.client)) : bool (match (Https.send c (Https.get api [ \"v1\" ])) ((Outcome.Done _) true) (_ false)))\n\
         (fn real ((env : Eio.env)) : bool (match (Https.client-of-env env) ((Ok c) (call c)) ((Error _) false)))\n\
         (fn double ((u : unit)) : Https.client (Https.Test.client (lambda ((r : Web.request)) (Web.empty 204))))\n"
      in
      let an = Nl.Driver.analyse ~file:"h.nl" src in
      Run.eq ~show:show_list (List.map Nl.Diag.code (List.filter Nl.Diag.is_error an.diags)) [];
      let t = Scope.snapshot ~target:Nl.Target.Ocaml [ ("h.nl", an) ] in
      let field k = function `Assoc l -> List.assoc k l | _ -> `Null in
      let j = Scope.to_json t in
      let net = match field "network" j with `Assoc l -> List.filter (fun (k, _) -> String.starts_with ~prefix:"https_" k) l | _ -> [] in
      Run.eq ~show (Yojson.Safe.to_string (`Assoc net)) {|{"https_clients":1,"https_sends":1,"https_test_clients":1,"https_with_quota":1}|};
      Run.eq ~show (Yojson.Safe.to_string (field "provenance_items" (field "trust" j))) {|{"Https.origin-of-config?":1}|};
      Run.eq ~show (Yojson.Safe.to_string (field "connections" j)) {|{"Https.client-of-env":1}|};
      Run.contains (Scope.to_text t) "network.https_sends: 1\n";
      Run.eq an.trust.provenance 1)
