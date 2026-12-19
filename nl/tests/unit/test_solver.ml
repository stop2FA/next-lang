(* The Z3 driver: protocol, budgets, model parsing, cache (M5; spec 06 §9). *)
open Nl

let z3_available () = Sys.command "command -v z3 >/dev/null 2>&1" = 0

let with_env name value f =
  let old = Sys.getenv_opt name in
  Unix.putenv name value;
  Fun.protect f ~finally:(fun () -> Unix.putenv name (Option.value old ~default:""))

let tmp_dir () =
  let f = Testlib.temp_file "nlz3" "" in
  Sys.remove f;
  Sys.mkdir f 0o755;
  f

(* Run [f] with a live solver and a fresh cache dir; always stops z3. *)
let with_solver f =
  if not (z3_available ()) then print_endline "  (skipped: z3 not on PATH)"
  else
    with_env "XDG_CACHE_HOME" (tmp_dir ()) (fun () ->
        match Solver.start () with
        | Error `Missing -> failwith "z3 missing"
        | Ok t -> Fun.protect (fun () -> f t) ~finally:(fun () -> Solver.stop t))


let bounds =
  let open Logic in
  ( [ ("i", Int); ("a", U "array<int>") ],
    [ Le (Num 0, Var "i"); Lt (Var "i", Measure ("alen", Int, [ Var "a" ])) ] )

let alen = Logic.Measure ("alen", Logic.Int, [ Logic.Var "a" ])

let script goal =
  let decls, hyps = bounds in
  Logic.to_smt ~model:false decls hyps goal

(* n+1 ints in [1,n], pairwise distinct: pigeonhole, a hard unsat for the arithmetic core. *)
let pigeon n =
  let b = Buffer.create 1024 in
  for i = 0 to n do
    Printf.bprintf b "(declare-const p%d Int)\n(assert (and (<= 1 p%d) (<= p%d %d)))\n" i i i n
  done;
  for i = 0 to n do
    for j = i + 1 to n do
      Printf.bprintf b "(assert (not (= p%d p%d)))\n" i j
    done
  done;
  Buffer.add_string b "(check-sat)\n";
  Buffer.contents b

let verdict_s = function
  | Solver.Unsat -> "unsat"
  | Solver.Sat _ -> "sat"
  | Solver.Timeout -> "timeout"
  | Solver.Unknown r -> "unknown:" ^ r

let init () =
  let open Logic in
  Run.register "solver: unsat and sat round trip (model has the counterexample)" (fun () ->
    with_solver (fun t ->
      let unsat_goal = Lt (Add (Var "i", Num 1), Add (alen, Num 1)) in
      Run.eq (verdict_s (Solver.check t ~script:(script unsat_goal) ())) "unsat";
      match Solver.check t ~script:(script (Lt (Add (Var "i", Num 1), alen))) () with
      | Solver.Sat m ->
        let has = List.exists (function Solver.Const { name = "i"; _ } -> true | _ -> false) m in
        Run.eq has true
      | v -> failwith ("expected sat, got " ^ verdict_s v)));
  Run.register "solver: version is reported" (fun () ->
    with_solver (fun t -> Run.eq (Solver.version t) Solver.z3_version));
  Run.register "solver: model parsing (int, bool, negative, sort values, measures)" (fun () ->
    let m =
      Solver.parse_model
        "(\n  ;; universe for list<int>:\n  ;;   list<int>!val!1 list<int>!val!0 \n  (declare-fun list<int>!val!1 () list<int>)\n  (forall ((x list<int>)) (or (= x list<int>!val!1) (= x list<int>!val!0)))\n  (define-fun y () list<int>\n    list<int>!val!1)\n  (define-fun n () Int\n    (- 5))\n  (define-fun b () Bool\n    true)\n  (define-fun k () Int 7)\n  (define-fun len%list<int> ((x!0 list<int>)) Int\n    (ite (= x!0 list<int>!val!0) 3\n    (ite (= x!0 list<int>!val!1) 4 0)))\n  (define-fun f ((x!0 Int) (x!1 Int)) Bool\n    (ite (and (= x!0 1) (= x!1 2)) true false))\n)"
    in
    let c name = List.find_map (function Solver.Const c when c.name = name -> Some (c.sort, c.value) | _ -> None) m in
    Run.eq (c "y") (Some ("list<int>", "<list<int>#1>"));
    Run.eq (c "n") (Some ("Int", "-5"));
    Run.eq (c "b") (Some ("Bool", "true"));
    Run.eq (c "k") (Some ("Int", "7"));
    let fn name = List.find_map (function Solver.Fn f when f.name = name -> Some (f.cases, f.default) | _ -> None) m in
    Run.eq (fn "len%list<int>") (Some ([ ([ "<list<int>#0>" ], "3"); ([ "<list<int>#1>" ], "4") ], "0"));
    Run.eq (fn "f") (Some ([ ([ "1"; "2" ], "true") ], "false")));
  Run.register "solver: a live sat model with a measure and a sort value parses" (fun () ->
    with_solver (fun t ->
      let decls = [ ("a", U "array<int>"); ("b", U "array<int>"); ("n", Int) ] in
      let alen x = Measure ("alen", Int, [ Var x ]) in
      let s = to_smt ~model:false decls [ Eq (Var "n", alen "a") ] (Eq (Var "a", Var "b")) in
      match Solver.check t ~script:s () with
      | Solver.Sat m ->
        let isfn = List.exists (function Solver.Fn { name; _ } -> name = "alen%array<int>" | _ -> false) m in
        let isval = List.exists (function Solver.Const { name = "a"; value; _ } -> String.length value > 2 && value.[0] = '<' | _ -> false) m in
        Run.eq (isfn, isval) (true, true)
      | v -> failwith ("expected sat, got " ^ verdict_s v)));
  Run.register "solver: a tiny rlimit gives Timeout where the default budget decides" (fun () ->
    with_solver (fun t ->
      let s = pigeon 6 in
      Run.eq (verdict_s (Solver.check t ~cache:false ~rlimit:1000 ~script:s ())) "timeout";
      Run.eq (verdict_s (Solver.check t ~cache:false ~script:s ())) "unsat";
      (* and an exhausted budget does not poison the process *)
      Run.eq (verdict_s (Solver.check t ~cache:false ~rlimit:1 ~script:s ())) "timeout";
      Run.eq (Solver.spawns t) 1));
  Run.register "solver: wall-clock expiry kills z3, gives Timeout, and the next check restarts" (fun () ->
    with_solver (fun t ->
      Run.eq (verdict_s (Solver.check t ~cache:false ~wall_s:0.2 ~script:(pigeon 9) ())) "timeout";
      Run.eq (verdict_s (Solver.check t ~cache:false ~script:(script (Lt (Var "i", Add (alen, Num 1)))) ())) "unsat";
      Run.eq (Solver.spawns t) 2));
  Run.register "solver: determinism across an unrelated obligation" (fun () ->
    with_solver (fun t ->
      let s = script (Lt (Add (Var "i", Num 1), alen)) in
      let first = Solver.check t ~cache:false ~script:s () in
      ignore (Solver.check t ~cache:false ~script:(pigeon 4) ());
      let second = Solver.check t ~cache:false ~script:s () in
      Run.eq (first = second) true;
      Run.eq (verdict_s first) "sat"));
  Run.register "solver: cache hit does not touch z3; ~cache:false bypasses" (fun () ->
    with_solver (fun t ->
      let s = script (Lt (Add (Var "i", Num 1), alen)) in
      let v1 = Solver.check t ~script:s () in
      Solver.stop t;
      let v2 = Solver.check t ~script:s () in
      Run.eq (v1 = v2) true;
      Run.eq (Solver.spawns t) 1;
      (* a stopped solver restarts only on a miss *)
      ignore (Solver.check t ~cache:false ~script:s ());
      Run.eq (Solver.spawns t) 2;
      (* the key distinguishes budgets and ignores constant names *)
      Run.eq (Cache.key ~version:"4.13.3" ~script:s ~rlimit:1 <> Cache.key ~version:"4.13.3" ~script:s ~rlimit:2) true;
      Run.eq (Sys.file_exists (Filename.concat (Cache.dir ()) (Cache.key ~version:(Solver.version t) ~script:s ~rlimit:Solver.default_rlimit ^ ".json"))) true));
  Run.register "solver: missing z3 gives Error `Missing" (fun () ->
    with_env "PATH" "/nonexistent" (fun () ->
      match Solver.start () with Error `Missing -> () | Ok t -> Solver.stop t; failwith "expected `Missing"));
  Run.register "solver: the cache key depends on the detected z3 version" (fun () ->
    let s = script (Lt (Var "i", alen)) in
    Run.eq (Cache.key ~version:"4.13.3" ~script:s ~rlimit:5 <> Cache.key ~version:"4.14.0" ~script:s ~rlimit:5) true;
    Run.eq (Cache.key ~version:"4.13.3" ~script:s ~rlimit:5 = Cache.key ~version:"4.13.3" ~script:s ~rlimit:5) true);
  Run.register "solver: a z3 (error ...) line is Unknown, never a verdict, never cached" (fun () ->
    with_solver (fun t ->
      let bad = "(assert (foo))\n" ^ script (Lt (Var "i", alen)) in
      (match Solver.check t ~script:bad () with
       | Solver.Unknown r -> Run.contains r "z3 error"
       | v -> failwith ("expected unknown, got " ^ verdict_s v));
      let key = Cache.key ~version:(Solver.version t) ~script:bad ~rlimit:Solver.default_rlimit in
      Run.eq (Sys.file_exists (Filename.concat (Cache.dir ()) (key ^ ".json"))) false));
  Run.register "solver: more than one (check-sat) is Unknown and not cached" (fun () ->
    with_solver (fun t ->
      let s = script (Lt (Var "i", alen)) in
      let two = s ^ "\n(check-sat)\n" in
      (match Solver.check t ~script:two () with
       | Solver.Unknown r -> Run.eq r "script has more than one (check-sat)"
       | v -> failwith ("expected unknown, got " ^ verdict_s v));
      let key = Cache.key ~version:(Solver.version t) ~script:two ~rlimit:Solver.default_rlimit in
      Run.eq (Sys.file_exists (Filename.concat (Cache.dir ()) (key ^ ".json"))) false));
  Run.register "solver: a corrupt cache file is a miss and is rewritten" (fun () ->
    with_solver (fun t ->
      let s = script (Lt (Add (Var "i", Num 1), alen)) in
      let key = Cache.key ~version:(Solver.version t) ~script:s ~rlimit:Solver.default_rlimit in
      let file = Filename.concat (Cache.dir ()) (key ^ ".json") in
      Cache.store key (`String "x");
      Out_channel.with_open_bin file (fun oc -> output_string oc "{garbage");
      Run.eq (verdict_s (Solver.check t ~script:s ())) "sat";
      Run.eq (Solver.spawns t) 1;
      Run.eq (Option.bind (Cache.lookup key) Solver.verdict_of_json <> None) true))

(* The cache key is α-canonical, so a hit gives the model back under the names of the script
   that hit it, never under the names of the script that filled the cache. *)
let init_cache_names () =
  Run.register "solver: a cache hit from an α-equivalent script carries this script's names" (fun () ->
    with_solver (fun t ->
      let open Logic in
      let s x = to_smt ~model:false [ (x, Int) ] [] (Lt (Var x, Num 0)) in
      let names v = match v with Solver.Sat m -> List.filter_map (function Solver.Const c -> Some c.name | _ -> None) m | _ -> [] in
      Run.eq (names (Solver.check t ~script:(s "b") ())) [ "b" ];
      let n = Solver.spawns t in
      Run.eq (names (Solver.check t ~script:(s "q") ())) [ "q" ];
      Run.eq (Solver.spawns t) n;
      (* the stored model is canonical, and a sat entry without the canonical mark is re-solved *)
      let key = Cache.key ~version:(Solver.version t) ~script:(s "q") ~rlimit:Solver.default_rlimit in
      (match Cache.lookup key with
       | Some j -> Run.contains (Yojson.Safe.to_string j) {|"const":"%0"|}
       | None -> failwith "not stored");
      Cache.store key (Solver.verdict_to_json (Solver.Sat [ Solver.Const { name = "b"; sort = "Int"; value = "-1" } ]));
      Run.eq (names (Solver.check t ~script:(s "q") ())) [ "q" ]))
