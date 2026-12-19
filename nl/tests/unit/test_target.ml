(* the Target option threaded like strict: Driver.opts, the CLI, nl serve,
   the canonical JSON (only melange changes it) and Testlib ?target. *)

let init () = ()

module Params = Nl.Params
module Target = Nl.Target

let j s = Yojson.Safe.from_string s

let () =
  Run.register "target: of_string and int_range" (fun () ->
      assert (Target.of_string "melange" = Some Target.Melange);
      assert (Target.of_string "ocaml" = Some Target.Ocaml);
      assert (Target.of_string "web" = None);
      assert (Target.to_string Target.Melange = "melange");
      assert (Target.int_range Target.Melange = (-2147483648, 2147483647));
      assert (Target.int_range Target.Ocaml = (-4611686018427387904, 4611686018427387903)));
  Run.register "target: driver default and Target.current" (fun () ->
      Nl.State.init ();
      assert ((Nl.Driver.default_opts ()).target = Target.Ocaml);
      ignore (Nl.Driver.analyse ~target:Target.Melange ~file:"t.nl" "(fn f ((x : int)) : int x)");
      assert (!Target.current = Target.Melange);
      Nl.State.reset ();
      assert (!Target.current = Target.Ocaml);
      ignore (Nl.Driver.analyse ~file:"t.nl" "(fn f ((x : int)) : int x)");
      assert (!Target.current = Target.Ocaml);
      ignore (Testlib.codes ~target:Target.Melange "(fn f ((x : int)) : int x)");
      assert (!Target.current = Target.Melange);
      Nl.State.reset ());
  Run.register "target: serve decodes target" (fun () ->
      let show = function Ok _ -> "ok" | Error m -> m in
      (match Params.decode "check" (Some (j {|{"files":["a.nl"],"target":"melange"}|})) with
       | Ok (Nl.Dispatch.Check { opts; _ }) -> assert (opts.target = Target.Melange)
       | _ -> failwith "decode melange");
      (match Params.decode "check" (Some (j {|{"files":["a.nl"]}|})) with
       | Ok (Nl.Dispatch.Check { opts; _ }) -> assert (opts.target = Target.Ocaml)
       | _ -> failwith "decode default");
      Run.eq ~show (Params.decode "check" (Some (j {|{"files":["a.nl"],"target":"web"}|})))
        (Error "parameter target must be \"ocaml\" or \"melange\"");
      (match Params.decode "sig" (Some (j {|{"target":"x.nl"}|})) with
       | Ok (Nl.Dispatch.Sig { target = "x.nl"; _ }) -> ()
       | _ -> failwith "sig keeps its string target"));
  Run.register "target: canonical json" (fun () ->
      let req t =
        Nl.Dispatch.Check { opts = { (Nl.Driver.default_opts ()) with target = t }; apply = None; files = [ "a.nl" ] }
      in
      let has_target r =
        match Nl.Dispatch.canonical r with
        | `Assoc l -> ( match List.assoc "opts" l with `Assoc o -> List.assoc_opt "target" o | _ -> failwith "opts")
        | _ -> failwith "canonical"
      in
      assert (has_target (req Target.Ocaml) = None);
      assert (has_target (req Target.Melange) = Some (`String "melange")));
  Run.register "target: cli flag" (fun () ->
      let root = Run.repo_root () in
      let exe = Filename.concat root "nl/_build/default/bin/main.exe" in
      let file = Testlib.temp_file "tgt" ".nl" in
      Out_channel.with_open_bin file (fun oc -> output_string oc "(fn f ((x : int)) : int x)\n");
      let run target =
        let argv = [| exe; "check"; "--target"; target; "--format"; "json"; file |] in
        let ((o, _, e) as p) = Unix.open_process_args_full exe argv (Unix.environment ()) in
        ignore (In_channel.input_all o); ignore (In_channel.input_all e);
        match Unix.close_process_full p with Unix.WEXITED n -> n | _ -> -1
      in
      let a = run "melange" and b = run "web" in
      Sys.remove file;
      if a <> 0 then failwith (Printf.sprintf "--target melange exited %d" a);
      if b <> 2 then failwith (Printf.sprintf "--target web exited %d" b))

(* [%in_range] follows the target, 32-bit under melange, in the solver preamble, Liquid's evaluation and
   refine's model display. *)

module Logic = Nl.Logic
module Liquid = Nl.Liquid

let under t f =
  Target.current := t;
  Fun.protect ~finally:(fun () -> Target.current := Target.Ocaml) f

(* 4x <= 2^32 - 4 fits 63 bits but not 32 *)
let quad = "(fn quad ((x : int)) : {r : int | (>= r x)} (requires (and (<= 0 x) (< x 1073741824))) (* 4 x))"

let in_tmp_xdg f =
  let d = Testlib.temp_file "nltgt" "" in
  Sys.remove d;
  Sys.mkdir d 0o755;
  let old = Sys.getenv_opt "XDG_CACHE_HOME" in
  Unix.putenv "XDG_CACHE_HOME" (Filename.concat d "xdg");
  let rec rm p = if Sys.is_directory p then (Array.iter (fun e -> rm (Filename.concat p e)) (Sys.readdir p); Sys.rmdir p) else Sys.remove p in
  Fun.protect
    ~finally:(fun () -> Unix.putenv "XDG_CACHE_HOME" (Option.value old ~default:""); try rm d with _ -> ())
    (fun () -> f d)

let z3_available () = Sys.command "command -v z3 >/dev/null 2>&1" = 0
let with_z3 f = if z3_available () then f () else Nl.Out.print_endline "  (skipped: z3 not on PATH)"
let sl l = "[" ^ String.concat ";" l ^ "]"
let has_sub hay needle =
  let n = String.length needle and h = String.length hay in
  let rec go i = i + n <= h && (String.sub hay i n = needle || go (i + 1)) in
  go 0
let find_sub hay needle =
  let n = String.length needle and h = String.length hay in
  let rec go i = if i + n > h then None else if String.sub hay i n = needle then Some i else go (i + 1) in
  go 0

let () =
  Run.register "target-refine: preamble" (fun () ->
      under Target.Melange (fun () ->
          Run.contains (Logic.preamble ()) "(and (<= (- 2147483648) x) (<= x 2147483647))";
          assert (not (has_sub (Logic.preamble ()) "4611686018427387903")));
      under Target.Ocaml (fun () ->
          Run.contains (Logic.preamble ()) "(and (<= (- 4611686018427387904) x) (<= x 4611686018427387903))"));
  Run.register "target-refine: liquid" (fun () ->
      let ev n = Liquid.eval [] [] (Logic.In_range (Logic.Num n)) in
      let show = function Some b -> string_of_bool b | None -> "None" in
      under Target.Ocaml (fun () ->
          Run.eq ~show (ev 3000000000) (Some true);
          Run.eq ~show (ev 2147483647) (Some true));
      under Target.Melange (fun () ->
          Run.eq ~show (ev 3000000000) (Some false);
          Run.eq ~show (ev (-2147483649)) (Some false);
          Run.eq ~show (ev 2147483647) (Some true);
          Run.eq ~show (ev (-2147483648)) (Some true);
          (* host overflow stays out of range *)
          Run.eq ~show (Liquid.eval [] [] (Logic.In_range (Logic.Add (Logic.Num Stdlib.max_int, Logic.Num 1)))) (Some false)));
  Run.register "target-refine: z flag" (fun () ->
      let z t = under t (fun () -> Logic.preamble ~z:true ()) in
      Run.eq ~show:Fun.id (z Target.Melange) (z Target.Ocaml);
      Run.contains (z Target.Melange) "(define-fun %in_range ((x Int)) Bool true)");
  Run.register "target-refine: quad" (fun () ->
      with_z3 (fun () ->
          in_tmp_xdg (fun _ ->
              Fun.protect ~finally:(fun () -> Target.current := Target.Ocaml) (fun () ->
                  (* one process, one proof cache: ocaml, then melange, then ocaml again (a cache hit) *)
                  Run.eq ~show:sl (Testlib.refine_codes ~target:Target.Ocaml quad) [];
                  Run.eq ~show:sl (Testlib.refine_codes ~target:Target.Melange quad) [ "refine/postcondition" ];
                  Run.eq ~show:sl (Testlib.refine_codes ~target:Target.Ocaml quad) [];
                  Run.eq ~show:sl (Testlib.refine_codes ~target:Target.Melange quad) [ "refine/postcondition" ]))));
  Run.register "target-refine: model display" (fun () ->
      with_z3 (fun () ->
          in_tmp_xdg (fun _ ->
              Fun.protect ~finally:(fun () -> Target.current := Target.Ocaml) (fun () ->
                  match Testlib.refine_diags ~target:Target.Melange quad with
                  | [ d ] -> (
                      let ce = Option.get d.counterexample in
                      match Yojson.Safe.Util.member "model" ce with
                      | `Assoc kvs ->
                          let ints = List.filter_map (function k, `Int n -> Some (k, n) | _ -> None) kvs in
                          let show_m () = Yojson.Safe.to_string (`Assoc kvs) in
                          (* every value shown is a 32-bit integer: an intermediate outside the range is meaningless *)
                          List.iter
                            (fun (k, n) ->
                              if n < -2147483648 || n > 2147483647 then
                                failwith (Printf.sprintf "%s = %d is outside 32 bits in %s" k n (show_m ())))
                            ints;
                          (match List.assoc_opt "x" ints with
                           | Some x when x >= 536870912 && x < 1073741824 -> ()
                           | _ -> failwith ("x is not a 32-bit overflowing witness in " ^ show_m ()));
                          Nl.Out.print_endline ("  model " ^ show_m ())
                      | _ -> failwith "model")
                  | ds -> failwith (Printf.sprintf "%d refine diags" (List.length ds))))));
  Run.register "target-refine: serve requests with differing targets" (fun () ->
      with_z3 (fun () ->
          in_tmp_xdg (fun d ->
              let file = Filename.concat d "quad.nl" in
              Out_channel.with_open_bin file (fun oc -> output_string oc (quad ^ "\n"));
              Fun.protect ~finally:(fun () -> Nl.State.reset ()) (fun () ->
                  let st = Nl.Serve.create ~cache:true () in
                  let check target =
                    let params = `Assoc ([ ("files", `List [ `String file ]) ] @ match target with Some t -> [ ("target", `String t) ] | None -> []) in
                    let req = `Assoc [ ("jsonrpc", `String "2.0"); ("id", `Int 1); ("method", `String "check"); ("params", params) ] in
                    match Nl.Serve.handle st (Yojson.Safe.to_string req) with Some r, _ -> r | None, _ -> failwith "no response"
                  in
                  let has r = has_sub r "refine/postcondition" in
                  (* each request sees its own bounds, in order: ocaml, melange, ocaml, melange *)
                  let r1 = check None in
                  let r2 = check (Some "melange") in
                  let r3 = check (Some "ocaml") in
                  let r4 = check (Some "melange") in
                  if has r1 then failwith ("ocaml request reported a postcondition:\n" ^ r1);
                  if not (has r2) then failwith ("melange request proved quad:\n" ^ r2);
                  if has r3 then failwith ("second ocaml request reported a postcondition:\n" ^ r3);
                  if not (has r4) then failwith ("second melange request proved quad:\n" ^ r4)))))

let () =
  Run.register "target-refine: with_target scopes current" (fun () ->
      Target.current := Target.Ocaml;
      Run.eq (Target.with_target Target.Melange (fun () -> Logic.int_range ())) (-2147483648, 2147483647);
      assert (!Target.current = Target.Ocaml);
      (try Target.with_target Target.Melange (fun () -> failwith "boom") with Failure _ -> ());
      assert (!Target.current = Target.Ocaml);
      Run.eq (Logic.int_range ()) (-(1 lsl 62), (1 lsl 62) - 1))

(* Target_check for both targets — whole prelude modules, (target ..) items each way, derivers and the
   target-tagged libraries.sexp. *)

module Target_check = Nl.Target_check
module Lib_table = Nl.Lib_table

let tc_msgs ?target src =
  List.filter_map (fun (d : Nl.Diag.t) -> if d.code = "emit/target-unsupported" then Some d.message else None) (Testlib.diags ?target src)

let mel = Target.Melange
let ocl = Target.Ocaml
let showl = sl
let counter = Test_ui_nl.counter

let () =
  Run.register "target-check: lib table" (fun () ->
      let t = Lazy.force Lib_table.table in
      Run.eq (List.length t) 13;
      let show_lib (l : Lib_table.lib) =
        Printf.sprintf "{%s %s %s}" l.nl l.findlib (match l.only with None -> "-" | Some t -> Target.to_string t)
      in
      let eq_lib a b = Run.eq ~show:show_lib a b in
      eq_lib (Option.get (Lib_table.find "eio")) { nl = "eio"; findlib = "nl_rt.eio"; only = Some Target.Ocaml };
      eq_lib (Option.get (Lib_table.find "melange.js")) { nl = "melange.js"; findlib = "melange.js"; only = Some Target.Melange };
      eq_lib (Option.get (Lib_table.find "melange-json")) { nl = "melange-json"; findlib = "melange-json"; only = Some Target.Melange };
      eq_lib (Option.get (Lib_table.find "qcheck")) { nl = "qcheck"; findlib = "qcheck-core"; only = Some Target.Ocaml };
      eq_lib (Option.get (Lib_table.find "re")) { nl = "re"; findlib = "re"; only = Some Target.Ocaml };
      Run.eq (Lib_table.find "nosuchlib" = None) true;
      (* the both-targets form *)
      (match Lib_table.parse "((a b) (c d melange))" with
       | [ { nl = "a"; findlib = "b"; only = None }; { nl = "c"; findlib = "d"; only = Some Target.Melange } ] -> ()
       | _ -> failwith "parse both/melange");
      List.iter
        (fun bad ->
          match Lib_table.parse bad with
          | _ -> failwith ("parsed " ^ bad)
          | exception Failure m -> if not (String.starts_with ~prefix:"libraries.sexp: " m) then failwith m)
        [ "((a b) (c))"; "((a b c d))"; "((a b web))"; "(a b)"; "((a b)) ((c d))"; "((a (b)))"; "((a b)" ];
      (* the compatible pair view *)
      Run.eq ~show:Fun.id (List.assoc "eio" (Lazy.force Nl.Emit_file.library_table)) "nl_rt.eio");
  Run.register "target-check: modules" (fun () ->
      let dec = "(fn f ((u : unit)) : bool (Option.is_some (Decimal.parse-cents? \"5\")))\n" in
      let eio = "(fn f ((env : Eio.env)) : unit (let ((_ (Eio.Stdenv.stdout env))) ()))\n" in
      let ins = "(type r (record (at : Instant.t)))\n" in
      let fmt = "(fn f ((n : int)) : string (Format.to-string Format.pp-int n))\n" in
      let one src m =
        Run.eq ~show:showl (Testlib.codes ~target:mel src) [ "emit/target-unsupported" ];
        Run.eq ~show:showl (tc_msgs ~target:mel src) [ m ];
        Run.eq ~show:showl (Testlib.codes ~target:ocl src) []
      in
      one eio "`Eio` is the ocaml target's capability root; a melange program's root is `Ui.env`";
      one fmt (List.assoc "Format" Target_check.melange_modules);
      (* Decimal and the time modules are lifted *)
      Run.eq ~show:showl (Testlib.codes ~target:mel dec) [];
      Run.eq ~show:showl (Testlib.codes ~target:mel ins) [];
      (* the same process, the other order: ocaml first, then melange *)
      Run.eq ~show:showl (Testlib.codes ~target:ocl eio) [];
      Run.eq ~show:showl (Testlib.codes ~target:mel eio) [ "emit/target-unsupported" ];
      Run.eq ~show:showl (List.map fst Target_check.melange_modules)
        [ "Eio"; "Sql"; "Mssql"; "Web"; "Par"; "Mutex"; "Stream"; "Lazy"; "Gen"; "Yojson"; "Sexp"; "Format"; "Regex"; "Https" ]);
  (* Https is ocaml-only; every item is (target ocaml), the module row names the reason *)
  Run.register "target-check: Https refused under melange" (fun () ->
      let src = "(fn f ((r : Https.response)) : int (Https.status-of r))\n" in
      let m = "the outbound HTTPS client over Eio and TLS has no melange runtime" in
      Run.eq ~show:Fun.id (List.assoc "Https" Target_check.melange_modules) m;
      Run.eq ~show:showl (List.sort_uniq compare (Testlib.codes ~target:mel src)) [ "emit/target-unsupported" ];
      Run.eq ~show:showl (List.sort_uniq compare (tc_msgs ~target:mel src))
        [ "`Https.response` exists under the ocaml target only"; "`Https.status-of` exists under the ocaml target only" ];
      Run.eq ~show:showl (Testlib.codes ~target:ocl src) []);
  (* Mssql is ocaml-only like Sql, with the twin message *)
  Run.register "target-check: Mssql refused under melange" (fun () ->
      let src = "(fn f ((t : Mssql.tls)) : int (match t (Mssql.Off 0) (_ 1)))\n" in
      let m = "`Mssql` needs SQL Server (nl_rt.tds), which has no melange runtime" in
      Run.eq ~show:Fun.id (List.assoc "Mssql" Target_check.melange_modules) m;
      Run.eq ~show:showl (Testlib.codes ~target:mel src) [ "emit/target-unsupported" ];
      Run.eq ~show:showl (tc_msgs ~target:mel src) [ m ];
      Run.eq ~show:showl (Testlib.codes ~target:ocl src) []);
  (* Web is ocaml-only; every item is (target ocaml), the module row names the reason *)
  Run.register "target-check: Web refused under melange" (fun () ->
      let src = "(fn f ((r : Web.request)) : Web.response (Web.empty 204))\n" in
      Run.eq ~show:Fun.id (List.assoc "Web" Target_check.melange_modules)
        "`Web` is the HTTP server half over Eio, which has no melange runtime";
      Run.eq ~show:showl (List.sort_uniq compare (Testlib.codes ~target:mel src)) [ "emit/target-unsupported" ];
      Run.eq ~show:showl (List.sort_uniq compare (tc_msgs ~target:mel src))
        [ "`Web.empty` exists under the ocaml target only"; "`Web.request` exists under the ocaml target only";
          "`Web.response` exists under the ocaml target only" ];
      Run.eq ~show:showl (Testlib.codes ~target:ocl src) []);
  Run.register "target-check: Eio.Disk refused under melange" (fun () ->
      let src = "(fn f ((d : Eio.Disk.t)) : int (Eio.Disk.length d))\n" in
      Run.eq ~show:showl (Testlib.codes ~target:mel src) [ "emit/target-unsupported" ];
      Run.eq ~show:showl (tc_msgs ~target:mel src)
        [ "`Eio` is the ocaml target's capability root; a melange program's root is `Ui.env`" ];
      Run.eq ~show:showl (Testlib.codes ~target:ocl src) []);
  Run.register "target-check: Stream and Lazy refused under melange" (fun () ->
      let stream = "(fn f ((u : unit)) : (Stream.t int) (Stream.make 2))\n" in
      let lazy_ = "(fn f ((u : unit)) : int (Lazy.force (Lazy.cell (lambda ((v : unit)) 1))))\n" in
      let one src m =
        let msgs = tc_msgs ~target:mel src in
        if msgs = [] then failwith "not refused";
        Run.eq ~show:showl (List.sort_uniq compare (Testlib.codes ~target:mel src)) [ "emit/target-unsupported" ];
        Run.eq ~show:showl msgs [ m ];
        Run.eq ~show:showl (Testlib.codes ~target:ocl src) []
      in
      one stream "`Stream` needs the Eio runtime; no melange form";
      one lazy_ "`Lazy` uses Stdlib.Mutex; no melange form");
  Run.register "target-check: ocaml items" (fun () ->
      let fold = "(fn total ((h : (Hashtbl.t string int))) : int (Hashtbl.fold (lambda ((k : string) (v : int) (a : int)) (+ a v)) h 0))\n" in
      let one src m =
        Run.eq ~show:showl (Testlib.codes ~target:mel src) [ "emit/target-unsupported" ];
        Run.eq ~show:showl (tc_msgs ~target:mel src) [ m ]
      in
      one fold "`Hashtbl.fold` visits in hash order, which differs under melange; use `Hashtbl.to-list` (sorted)";
      Run.eq ~show:showl (Testlib.codes ~target:ocl fold) [];
      one "(fn f ((u : unit)) : bool (Option.is_some (Secret.of-env? \"K\")))\n"
        "`Secret.of-env?` reads the process environment, which a browser does not have";
      one "(fn f ((u : unit)) : unit (prerr_endline \"x\"))\n"
        "`prerr_endline` writes bytes the browser console shows as Latin-1; use `Ui.log`";
      (* the hash folds are lifted, their values per target *)
      Run.eq ~show:showl (Testlib.codes ~target:mel "(fn f ((t : Req.text)) : int (Req.hash-fold-text 0 t))\n") [];
      one (counter ^ "(test \"t\" (let ((t0 (Ui.Test.start (program ())))) (do (Ui.Test.stop t0) (= 1 1))))\n")
        "`Ui.Test` runs under the ocaml target; a melange program runs in the browser with `Ui.run`";
      Run.eq ~show:showl
        (Testlib.codes ~target:mel "(fn l ((h : (Hashtbl.t string int))) : int (List.length (Hashtbl.to-list h)))\n") []);
  (* select reads the process environment; the table, settings and readers are target-neutral *)
  Run.register "target-check: Deploy.select refused under melange, the table accepted" (fun () ->
    let mint env = Printf.sprintf "(Deploy.%s-settings ~host:\"h\" ~port:1 ~database:\"d\" ~user:\"u\" ~password_env:\"P\")" env in
    let table =
      Printf.sprintf "(fn site ((u : unit)) : Deploy.table (Deploy.table ~dev:%s ~test:%s ~staging:Deploy.no-staging ~prod:%s))\n\
                      (fn label ((sel : Deploy.selected)) : string (match sel ((Deploy.Prod s) (Deploy.host s)) (_ (Deploy.name-of sel))))\n"
        (mint "dev") (mint "test") (mint "prod")
    in
    Run.eq ~show:showl (Testlib.codes ~target:mel table) [];
    Run.eq ~show:showl (Testlib.codes ~target:ocl table) [];
    let msg = "`Deploy.select` reads the process environment; the browser has none" in
    let root = Nl.Env.prelude () in
    let v = Hashtbl.find (Hashtbl.find root.modules "Deploy").values "select" in
    Run.eq ~show:(function Some s -> s | None -> "None") (Target_check.refused_value ~target:mel [ "Deploy" ] "select" v) (Some msg);
    Run.eq (Target_check.refused_value ~target:ocl [ "Deploy" ] "select" v) None;
    let sel = table ^ "(fn pick ((env : Eio.env) (t : Deploy.table)) : string (match (Deploy.select env t) ((Ok s) (label s)) ((Error _) \"none\")))\n" in
    if not (List.mem msg (tc_msgs ~target:mel sel)) then failwith (String.concat " | " (tc_msgs ~target:mel sel));
    if String.length msg > 160 then failwith "long");
  (* JavaScript toFixed rounds half up (0.125 -> "0.13") and throws past 100 digits *)
  Run.register "target-check: Float.to_fixed" (fun () ->
      let msg = "`Float.to_fixed` rounds differently under melange (JavaScript `toFixed` rounds half up and throws past 100 digits)" in
      List.iter
        (fun src ->
          Run.eq ~show:showl (Testlib.codes ~target:mel src) [ "emit/target-unsupported" ];
          Run.eq ~show:showl (tc_msgs ~target:mel src) [ msg ];
          Run.eq ~show:showl (Testlib.codes ~target:ocl src) [])
        [ "(fn f ((x : float)) : string (Float.to_fixed 2 x))\n"; "(fn g ((x : float)) : int (String.length (Float.to_fixed 101 x)))\n" ]);
  (* the items whose OCaml type exposes a wide count as an int, and the three Decimal helpers whose total
     results exceed 32 bits, are (target ocaml), each family with its message; the rest of Decimal, Instant,
     Duration, Date, Tz, Datetime, Idem and Hash is available under melange *)
  Run.register "target-check: Decimal helpers beyond 32 bits" (fun () ->
      let wide n =
        if String.length n > 3 && String.sub n (String.index n '.' + 1) 3 = "of-" then
          Printf.sprintf "`%s` takes a wide count as a 32-bit `int` under melange; use `Instant.of-float-seconds?`, `Instant.parse?` or `Duration.of-ms`" n
        else
          Printf.sprintf "`%s` exposes a wide count as a 32-bit `int` under melange; use `Instant.to-float-seconds`, `Duration.to-ms` or `Datetime`" n
      in
      let dec n = Printf.sprintf "`%s` can exceed 32 bits under melange; use `Decimal.mul-div-floor` (an option)" n in
      List.iter
        (fun (src, n) ->
          Run.eq ~show:showl (Testlib.codes ~target:mel src) [ "emit/target-unsupported" ];
          Run.eq ~show:showl (tc_msgs ~target:mel src) [ (if String.starts_with ~prefix:"Decimal." n then dec n else wide n) ];
          Run.eq ~show:showl (Testlib.codes ~target:ocl src) [])
        [ ("(fn f ((u : unit)) : int (Decimal.mul-bp 100 5))\n", "Decimal.mul-bp");
          ("(fn f ((u : unit)) : int (Decimal.mul-bp-ticks 100 5))\n", "Decimal.mul-bp-ticks");
          ("(fn f ((u : unit)) : int (Decimal.notional 100 5))\n", "Decimal.notional");
          ("(fn f ((n : int)) : Instant.t (Instant.of-unix-us n))\n", "Instant.of-unix-us");
          ("(fn f ((i : Instant.t)) : int (Instant.to-unix-us i))\n", "Instant.to-unix-us");
          ("(fn f ((n : int)) : Instant.t (Instant.of-unix-ms n))\n", "Instant.of-unix-ms");
          ("(fn f ((i : Instant.t)) : int (Instant.to-unix-ms i))\n", "Instant.to-unix-ms");
          ("(fn f ((n : int)) : Instant.t (Instant.of-unix-seconds n))\n", "Instant.of-unix-seconds");
          ("(fn f ((i : Instant.t)) : int (Instant.to-unix-seconds i))\n", "Instant.to-unix-seconds");
          ("(fn f ((n : int)) : Duration.t (Duration.of-us n))\n", "Duration.of-us");
          ("(fn f ((d : Duration.t)) : int (Duration.to-us d))\n", "Duration.to-us") ]);
  Run.register "target-check: time, Decimal, Idem and Hash under melange" (fun () ->
      List.iter
        (fun src ->
          Run.eq ~show:showl (Testlib.codes ~target:mel src) [];
          Run.eq ~show:showl (Testlib.codes ~target:ocl src) [])
        [ "(fn f ((s : string)) : bool (Option.is_some (Instant.parse? s)))\n";
          "(fn f ((i : Instant.t)) : int (Datetime.hour (Datetime.in-zone Tz.utc-zone i)))\n";
          "(fn f ((s : string)) : bool (Option.is_some (Decimal.parse-cents? s)))\n";
          "(fn f ((u : unit)) : string (Decimal.format 5 2))\n";
          "(fn f ((u : unit)) : Idem.key (Idem.of-parts [\"a\" \"b\"]))\n";
          "(fn f ((n : int)) : int (Hash.finish (Hash.fold-int Hash.init n)))\n";
          "(fn f ((i : Instant.t)) : int (Instant.hash-fold-t 0 i))\n";
          "(fn f ((d : Duration.t)) : int (+ (Duration.to-ms d) (Duration.to-seconds (Duration.of-ms 5))))\n";
          "(fn f ((i : Instant.t)) : float (Instant.to-float-seconds (Instant.add i (Duration.of-seconds 1))))\n";
          "(fn f ((n : int)) : Duration.t (Duration.scale (Duration.add (Duration.of-minutes n) (Duration.of-hours 1)) 2))\n";
          "(fn f ((n : int)) : Duration.t (Duration.of-days n))\n";
          "(fn f ((a : int) (b : int)) : bool (Option.is_some (Decimal.mul-div-floor a b 100)))\n";
          "(type r (record (at : Instant.t) (amount : Decimal.cents) (d : Date.t)) (derive eq hash of-req-json))\n" ];
      (* Ui.instant is target-free (Ui.now is milliseconds on both targets), floored to microseconds *)
      let ui = "(fn f ((t : Ui.now)) : float (Instant.to-float-seconds (Ui.instant t)))\n" in
      Run.eq ~show:showl (Testlib.codes ~target:mel ui) [];
      Run.eq ~show:showl (Testlib.codes ~target:ocl ui) [];
      Run.eq (Nl_rt.Wide.to_int (Nl_rt.Ui.instant 1500.25), Nl_rt.Wide.to_int (Nl_rt.Ui.instant (-0.0005))) (1500250, -1);
      Run.eq (List.map (fun x -> Nl_rt.Wide.to_int (Nl_rt.Ui.instant x)) [ Float.nan; Float.infinity; Float.neg_infinity; 5e15; -1e16 ]) [ 0; 0; 0; 0; 0 ];
      (* Intl's longOffset names, parsed natively (the Intl calls themselves are the e2e's) *)
      Run.eq ~show:(fun l -> String.concat ", " (List.map (function Some n -> string_of_int n | None -> "none") l))
        (List.map Nl_rt.Ui.parse_gmt_offset
           [ "GMT"; "GMT+02:00"; "GMT-04:56:02"; "GMT+00:00"; "GMT-05:00"; "GMT+05:45"; "GMT+14:00"; "UTC"; ""; "GMT+2";
             "GMT+02"; "GMT 02:00"; "GMT+02:60"; "GMT+02:00:"; "GMT+0a:00"; "gmt+02:00"; "GMT+02-00" ])
        [ Some 0; Some 7200; Some (-17762); Some 0; Some (-18000); Some 20700; Some 50400; None; None; None; None; None; None;
          None; None; None; None ];
      (* Ui.local-zone? and Ui.zone? are melange items, borrowing env *)
      let zones =
        "(fn f ((e : Ui.env)) : int (match (tuple (Ui.local-zone? e) (Ui.zone? e \"America/Chicago\")) ((tuple (Some _) (Some _)) 1) (_ 0)))\n"
      in
      let zones_main =
        "(fn main ((e : Ui.env)) : unit (let ((n (match (tuple (Ui.local-zone? e) (Ui.zone? e \"America/Chicago\")) ((tuple (Some _) (Some _)) 1) (_ 0)))) (Ui.run e (Ui.make ~init:(lambda ((_ : unit)) (tuple n [])) ~update:(lambda ((w : int) (_ : unit)) (tuple w [])) ~view:(lambda ((_ : int)) (Ui.text \"\")) ~subs:(lambda ((_ : int)) [])))))\n"
      in
      Run.eq ~show:showl (Testlib.codes ~target:mel zones_main) [];
      Run.eq ~show:showl (tc_msgs ~target:ocl zones)
        [ "`Ui.env` is the melange target's capability root; an ocaml program's root is `Eio.env`"; "`Ui.local-zone?` needs `--target melange`";
          "`Ui.zone?` needs `--target melange`" ];
      (* the Yojson, Sexp, Gen and Sql hooks of the lifted modules stay refused through their types *)
      Run.eq ~show:showl (tc_msgs ~target:mel "(fn f ((c : Decimal.cents)) : Yojson.Safe.t (Decimal.cents-to-yojson c))\n")
        [ List.assoc "Yojson" Target_check.melange_modules ];
      Run.eq ~show:showl (Testlib.codes ~target:mel "(fn f ((c : Decimal.cents)) : Yojson.Safe.t (Decimal.cents-to-yojson c))\n")
        [ "emit/target-unsupported" ];
      Run.eq ~show:showl
        (Testlib.codes ~target:mel "(fn total ((h : (Hashtbl.t string int))) : unit (Hashtbl.iter (lambda ((k : string) (v : int)) ()) h))\n")
        [ "emit/target-unsupported" ]);
  Run.register "target-check: melange items under ocaml" (fun () ->
      let run = "(fn main ((env : Ui.env)) : unit (Ui.run env (program ())))\n" in
      (* main's Ui.env parameter is emit/target-main, not a second type refusal *)
      Run.eq ~show:showl (tc_msgs ~target:ocl (counter ^ run))
        [ "`Ui.run` needs `--target melange`; under the ocaml target, run the program with `Ui.Test`" ];
      Run.eq ~show:showl (Testlib.codes ~target:ocl (counter ^ run)) [ "emit/target-main"; "emit/target-unsupported" ];
      Run.eq ~show:showl (tc_msgs ~target:ocl (counter ^ "(fn start ((env : Ui.env)) : unit (Ui.run env (program ())))\n"))
        [ "`Ui.env` is the melange target's capability root; an ocaml program's root is `Eio.env`";
          "`Ui.run` needs `--target melange`; under the ocaml target, run the program with `Ui.Test`" ];
      let q = "(fn f ((e : Ui.env)) : int (List.length (Ui.query e)))\n" in
      Run.eq ~show:showl (tc_msgs ~target:ocl q)
        [ "`Ui.env` is the melange target's capability root; an ocaml program's root is `Eio.env`"; "`Ui.query` needs `--target melange`" ];
      (* under melange the same items are clean (env consumed by run) *)
      Run.eq ~show:showl (Testlib.codes ~target:mel (counter ^ run)) [];
      let qr = "(fn main ((e : Ui.env)) : unit (let ((n (List.length (Ui.query e)))) (Ui.run e (program ()))))\n" in
      Run.eq ~show:showl (Testlib.codes ~target:mel (counter ^ qr)) []);
  Run.register "target-check: allowed" (fun () ->
      let src =
        counter
        ^ "(type body (record (title : Req.text) (seen : bool)) (derive eq compare of-req-json))\n\
           (fn page ((t : Req.text)) : Html.t (Html.concat [(Html.of-req t) (Html.text \"x\")]))\n\
           (fn link ((s : string)) : string (match (Url.of-string? s) ((Some u) (Url.to-string u)) (None \"\")))\n\
           (fn ok ((o : (Outcome.t int string))) : bool (match o ((Outcome.Done _) true) (_ false)))\n\
           (fn js ((t : Req.text)) : bool (Option.is_some (Req.json? t)))\n\
           (fn put ((h : (Hashtbl.t string int))) : unit (Hashtbl.replace h \"a\" 1))\n"
      in
      Run.eq ~show:showl (Testlib.codes ~target:mel src) []);
  Run.register "target-check: derivers" (fun () ->
      let src = "(type t (record (a : int)) (derive yojson sexp))\n" in
      let ds = List.filter (fun (d : Nl.Diag.t) -> d.code = "emit/target-unsupported") (Testlib.diags ~target:mel src) in
      Run.eq ~show:showl (Testlib.codes ~target:mel src) [ "emit/target-unsupported"; "emit/target-unsupported" ];
      Run.eq ~show:showl (List.map (fun (d : Nl.Diag.t) -> d.message) ds)
        [ "`(derive yojson)` has no melange runtime; under `--target melange` derive show, eq, compare, hash, of-req-json, to-req-json or route-params";
          "`(derive sexp)` has no melange runtime; under `--target melange` derive show, eq, compare, hash, of-req-json, to-req-json or route-params" ];
      (* at the derive clause: (derive yojson sexp) is the record's third element *)
      List.iter
        (fun (d : Nl.Diag.t) ->
          let sp = d.primary.span in
          Run.eq ~show:Fun.id (String.sub src sp.start.off (sp.stop.off - sp.start.off)) "(derive yojson sexp)")
        ds;
      Run.eq ~show:showl (Testlib.codes ~target:ocl src) [];
      Run.eq ~show:showl (Testlib.codes ~target:mel "(type t (record (a : int)) (derive show))\n") [];
      (* (derive hash) is tabled; its values are per target *)
      Run.eq ~show:showl (Testlib.codes ~target:mel "(type t (| A B) (derive hash))\n") []);
  Run.register "target-check: require by tag" (fun () ->
      let src = "(require eio)\n(fn f ((x : int)) : int x)\n" in
      let ds = Testlib.diags ~target:mel src in
      Run.eq ~show:showl (List.map Nl.Diag.code ds) [ "emit/target-unsupported" ];
      let d = List.hd ds in
      Run.eq ~show:Fun.id d.message "library `eio` has no melange build; it exists under the ocaml target only";
      Run.eq ~show:Fun.id (String.sub src d.primary.span.start.off (d.primary.span.stop.off - d.primary.span.start.off)) "(require eio)";
      Run.eq ~show:showl (Testlib.codes ~target:ocl src) [];
      Run.eq ~show:showl (tc_msgs ~target:ocl "(require melange-json)\n(fn f ((x : int)) : int x)\n")
        [ "library `melange-json` is a melange library; it needs `--target melange`" ]);
  Run.register "target-check: query names" (fun () ->
      let ui = Hashtbl.find (Nl.Env.prelude ()).modules "Ui" in
      let v = Hashtbl.find ui.values "query" in
      Run.eq ~show:Fun.id (Nl.Ty.to_string (Nl.Ty.instantiate 1 v.scheme)) "(-> Ui.env (list (tuple Req.text Req.text)))");
  Run.register "target-check: refused_value" (fun () ->
      let root = Nl.Env.prelude () in
      let v mp n = Hashtbl.find (List.fold_left (fun m x -> Hashtbl.find m.Nl.Env.modules x) root mp).values n in
      let show = function Some s -> s | None -> "None" in
      Run.eq ~show (Target_check.refused_value ~target:mel [ "Hashtbl" ] "iter" (v [ "Hashtbl" ] "iter"))
        (Some "`Hashtbl.iter` visits in hash order, which differs under melange; use `Hashtbl.to-list` (sorted)");
      Run.eq ~show (Target_check.refused_value ~target:ocl [ "Hashtbl" ] "iter" (v [ "Hashtbl" ] "iter")) None;
      Run.eq ~show (Target_check.refused_value ~target:mel [ "Req" ] "text-to-sql" (v [ "Req" ] "text-to-sql"))
        (Some "`Req.text-to-sql` builds a `Sql.value`; `Sql` has no melange runtime");
      Run.eq ~show (Target_check.refused_value ~target:mel [ "Sql" ] "read-query" (v [ "Sql" ] "read-query"))
        (Some "`Sql` needs Postgres (pgx), which has no melange runtime");
      Run.eq ~show (Target_check.refused_value ~target:mel [ "List" ] "map" (v [ "List" ] "map")) None;
      Run.eq ~show (Target_check.refused_value ~target:ocl [ "Ui" ] "hash" (v [ "Ui" ] "hash")) (Some "`Ui.hash` needs `--target melange`"));
  Run.register "target-check: message length" (fun () ->
      let long = String.make 300 'x' in
      let ms =
        List.map snd Target_check.melange_modules
        @ [ Target_check.item_message ~target:mel long; Target_check.item_message ~target:ocl long;
            Target_check.item_message ~target:mel "Duration.of-us"; Target_check.item_message ~target:mel "Hashtbl.fold";
            Target_check.item_message ~target:mel "Instant.to-unix-seconds"; Target_check.item_message ~target:mel "Decimal.mul-bp-ticks"; Target_check.item_message ~target:mel "Decimal.notional";
            Target_check.item_message ~target:mel "Secret.of-env?"; Target_check.item_message ~target:mel "Req.text-to-sql";
            Target_check.item_message ~target:mel "prerr_endline"; Target_check.item_message ~target:mel "Ui.Test.t";
            Target_check.item_message ~target:ocl "Ui.run"; Target_check.item_message ~target:ocl "Ui.env";
            Target_check.deriver_message long; Target_check.require_message ~target:mel long;
            Target_check.require_message ~target:ocl long ]
      in
      List.iter
        (fun m ->
          if String.length m > 160 then failwith (Printf.sprintf "%d bytes: %s" (String.length m) m);
          if String.ends_with ~suffix:"." m then failwith ("trailing period: " ^ m))
        ms)

(* a refinement alias (Decimal.cents) resolves to int, so the written types are scanned *)
let () =
  (* Decimal is lifted, so its refinement aliases are written freely under melange *)
  Run.register "target-check: refinement aliases" (fun () ->
      List.iter
        (fun src ->
          Run.eq ~show:showl (Testlib.codes ~target:mel src) [];
          Run.eq ~show:showl (tc_msgs ~target:ocl src) [])
        [ "(fn f ((x : Decimal.cents)) : int 0)\n";
          "(fn f ((u : unit)) : Decimal.cents 5)\n";
          "(open Decimal)\n(fn f ((x : cents)) : int 0)\n";
          "(val c : Decimal.cents 5)\n";
          "(fn f ((u : unit)) : int (let ((x (: 5 Decimal.cents))) 0))\n";
          "(type r (record (c : Decimal.cents)) (derive show))\n" ];
      Run.eq ~show:showl (Testlib.codes ~target:mel "(fn f ((x : int)) : int x)\n") [];
      (* a user type of the same bare name is not the opened module's *)
      Run.eq ~show:showl (tc_msgs ~target:mel "(type cents (| C))\n(fn f ((x : cents)) : int 0)\n") [])

(* main and integer literals by target; the melange dune project (lang 3.8, @mel, bin/main.ml), the
   emitter's target parameters and the refusals. *)

let msgs_of code ?target src =
  List.filter_map (fun (d : Nl.Diag.t) -> if d.code = code then Some d.message else None) (Testlib.diags ?target src)

let main_mel = "under `--target melange`, `main` takes `Ui.env`, not `Eio.env`: the browser is a melange program's root"
let main_ocl = "`main` takes `Ui.env` only under `--target melange`; an ocaml program's `main` takes `Eio.env`"
let int_msg n = Printf.sprintf "integer literal %d is outside the melange int range -2147483648..2147483647" n

let with_tmp files f =
  let d = Testlib.temp_dir "nl-tgt" "" in
  List.iter (fun (n, c) -> Out_channel.with_open_bin (Filename.concat d n) (fun oc -> output_string oc c)) files;
  f d

let () =
  Run.register "target-emit: main by target" (fun () ->
      let eio = "(fn main ((env : Eio.env)) : unit ())\n" in
      Run.eq ~show:showl (Testlib.codes ~target:mel eio) [ "emit/target-main" ];
      Run.eq ~show:showl (msgs_of "emit/target-main" ~target:mel eio) [ main_mel ];
      Run.eq ~show:showl (Testlib.codes ~target:ocl eio) [];
      let ui = counter ^ "(fn main ((env : Ui.env)) : unit (Ui.run env (program ())))\n" in
      Run.eq ~show:showl (Testlib.codes ~target:ocl ui) [ "emit/target-main"; "emit/target-unsupported" ];
      Run.eq ~show:showl (msgs_of "emit/target-main" ~target:ocl ui) [ main_ocl ];
      Run.eq ~show:showl (tc_msgs ~target:ocl ui)
        [ "`Ui.run` needs `--target melange`; under the ocaml target, run the program with `Ui.Test`" ];
      Run.eq ~show:showl (Testlib.codes ~target:mel ui) [];
      (* only a top-level main; another fn's parameter keeps its type refusal *)
      Run.eq ~show:showl (Testlib.codes ~target:mel "(module M (fn main ((env : Eio.env)) : unit ()))\n") [ "emit/target-unsupported" ];
      Run.eq ~show:showl (Testlib.codes ~target:mel "(fn start ((env : Eio.env)) : unit ())\n") [ "emit/target-unsupported" ]);
  Run.register "target-emit: int literals" (fun () ->
      let clean src = Run.eq ~show:showl (Testlib.codes ~target:mel src) []; Run.eq ~show:showl (Testlib.codes ~target:ocl src) [] in
      let one src n =
        Run.eq ~show:showl (Testlib.codes ~target:mel src) [ "emit/target-int" ];
        Run.eq ~show:showl (msgs_of "emit/target-int" ~target:mel src) [ int_msg n ];
        Run.eq ~show:showl (Testlib.codes ~target:ocl src) []
      in
      clean "(fn f ((u : unit)) : int 2147483647)\n";
      clean "(fn f ((u : unit)) : int -2147483648)\n";
      one "(fn f ((u : unit)) : int 2147483648)\n" 2147483648;
      one "(fn f ((u : unit)) : int -2147483649)\n" (-2147483649);
      one "(fn f ((x : {v : int | (< v 5000000000)})) : int 0)\n" 5000000000;
      one "(fn f ((x : int)) : int (match x (3000000000 1) (_ 0)))\n" 3000000000;
      (* in these programs the solver context would be inconsistent, so check (not only emit) reports them *)
      one "(fn f () : int (ensures (= result 0)) (let ((y 3000000000)) 1))\n" 3000000000;
      one "(fn f ((x : int)) : int (ensures (= result 0)) (if (= x 3000000000) 1 0))\n" 3000000000;
      one "(fn f ((x : int)) : int (requires (< x 3000000000)) x)\n" 3000000000;
      one "(fn f ((u : unit)) : {r : int | (< r 3000000000)} 0)\n" 3000000000;
      one "(type small {v : int | (< v 3000000000)})\n" 3000000000;
      one "(fn ok ((n : int)) : int n)\n(sig S (val g : (-> {v : int | (< v 3000000000)} int)))\n" 3000000000;
      one "(val k : {v : int | (< v 3000000000)} 1)\n" 3000000000;
      one "(fn f ((u : unit)) : int (let ((g (lambda ((x : {v : int | (< v 3000000000)})) x))) (g 1)))\n" 3000000000;
      (* one diagnostic per literal occurrence *)
      Run.eq ~show:showl (Testlib.codes ~target:mel "(fn f ((u : unit)) : int (+ 3000000000 4000000000))\n")
        [ "emit/target-int"; "emit/target-int" ]);
  Run.register "target-emit: an out-of-range literal is reported with refinement on" (fun () ->
      with_z3 (fun () ->
          List.iter
            (fun src -> Run.eq (List.mem "emit/target-int" (List.map Nl.Diag.code (snd (Nl.Driver.check_source ~refine:true ~target:mel ~file:"lit.nl" src)))) true)
            [ "(fn f () : int (ensures (= result 0)) (let ((y 3000000000)) 1))\n";
              "(fn f ((x : int)) : int (ensures (= result 0)) (if (= x 3000000000) 1 0))\n" ]));
  Run.register "target-emit: lambda written types" (fun () ->
      let src = "(fn f ((u : unit)) : int (let ((g (lambda ((x : (Sql.conflicts int))) x))) 0))\n" in
      (* Decimal is lifted; Sql.conflicts is an alias of a refused module naming no Sql type *)
      Run.eq ~show:showl (tc_msgs ~target:mel src) [ List.assoc "Sql" Target_check.melange_modules ];
      Run.eq ~show:showl (Testlib.codes ~target:ocl src) []);
  Run.register "target-emit: user nli written types" (fun () ->
      with_tmp [ ("price.nli", "(val price : Sql.value)\n") ] (fun d ->
          let src = "(import Price (ocaml \"price.nli\"))\n(fn f ((u : unit)) : int 0)\n" in
          let file = Filename.concat d "t.nl" in
          let ds t = List.filter (fun (d : Nl.Diag.t) -> d.code = "emit/target-unsupported") (snd (Testlib.run ~send:false ~target:t ~file src)) in
          (match ds mel with
           | [ x ] ->
               Run.eq ~show:Fun.id x.message (List.assoc "Sql" Target_check.melange_modules);
               (* at the (import ..) form *)
               Run.eq ~show:Fun.id (String.sub src x.primary.span.start.off (x.primary.span.stop.off - x.primary.span.start.off))
                 "(import Price (ocaml \"price.nli\"))"
           | l -> failwith (Printf.sprintf "%d diagnostics" (List.length l)));
          Run.eq (ds ocl) []));
  (* a use, under melange, of an item whose row holds an ocaml-only table tag is
     nli/catch-target at every use, whatever (target ..) the item carries; a Both tag passes *)
  Run.register "target-emit: nli/catch-target" (fun () ->
      let nli =
        "(val rm : (-> string (result unit (| (Unix_error string string string)))) (shim \"Unix.unlink\") (catch Unix_error))\n\
         (val rm2 : (-> string (result unit (| (Unix_error string string string)))) (shim \"Unix.unlink\") (catch Unix_error) (target ocaml))\n\
         (val num : (-> string (result int (| (Failure string) Not_found))) (shim \"int_of_string\") (catch Failure Not_found))\n\
         (val io : (-> string (result unit (| (Io string)))) (shim \"M.io\") (catch Io))\n\
         (val rm3 : (-> string int (result unit (| (Unix_error string string string)))) (shim \"M.rm3\") (catch Unix_error))\n"
      in
      with_tmp [ ("r.nli", nli) ] (fun d ->
          let file = Filename.concat d "t.nl" in
          let ds t src = List.filter (fun (d : Nl.Diag.t) -> d.code = "nli/catch-target") (snd (Testlib.run ~send:false ~target:t ~file src)) in
          let imp = "(import R (ocaml \"r.nli\"))\n" in
          let uses = "(fn f ((p : string)) : bool (Result.is_ok (R.rm p)))\n(fn f2 ((p : string)) : bool (Result.is_ok (R.rm p)))\n(fn g ((p : string)) : bool (Result.is_ok (R.rm2 p)))\n(fn h ((p : string)) : bool (Result.is_ok (R.io p)))\n" in
          let src = imp ^ uses in
          let got = ds mel src in
          Run.eq ~show:showl (List.map (fun (d : Nl.Diag.t) -> d.message) got)
            [ "`Unix_error` exists only natively; this file targets melange"; "`Unix_error` exists only natively; this file targets melange";
              "`Unix_error` exists only natively; this file targets melange"; "`Io` exists only natively; this file targets melange" ];
          (* at each use *)
          Run.eq ~show:showl
            (List.map (fun (d : Nl.Diag.t) -> String.sub src d.primary.span.start.off (d.primary.span.stop.off - d.primary.span.start.off)) got)
            [ "R.rm"; "R.rm"; "R.rm2"; "R.io" ];
          List.iter (fun (d : Nl.Diag.t) -> if String.length d.message > 160 then failwith d.message) got;
          Run.eq (ds ocl src) [];
          (* a first-class use and a partial application are uses too, once each *)
          let at src = List.map (fun (d : Nl.Diag.t) -> String.sub src d.primary.span.start.off (d.primary.span.stop.off - d.primary.span.start.off)) (ds mel src) in
          let fc = imp ^ "(fn k ((s : string)) : (-> string (result unit (| (Unix_error string string string)))) (if (= s \"\") R.rm R.rm))\n" in
          Run.eq ~show:showl (at fc) [ "R.rm"; "R.rm" ];
          let pa = imp ^ "(fn k ((s : string)) : (-> int (result unit (| (Unix_error string string string)))) (R.rm3 s))\n" in
          Run.eq ~show:showl (at pa) [ "R.rm3" ];
          (* a Both row passes under melange; an import alone is no use *)
          Run.eq (ds mel (imp ^ "(fn f ((s : string)) : bool (Result.is_ok (R.num s)))\n")) [];
          Run.eq (ds mel (imp ^ "(fn f ((s : string)) : int 0)\n")) []));
  Run.register "target-emit: melange project" (fun () ->
      let files = Nl.Dune_gen.melange_project ~name:"counter" ~requires:[] ~has_main:true in
      let show l = String.concat "\n----\n" (List.map (fun (p, t) -> p ^ ":\n" ^ t) l) in
      Run.eq ~show files
        [ ("dune-project", "(lang dune 3.8)\n(using melange 0.1)\n\n(name counter)\n");
          ("dune", "(env\n (_\n  (flags (:standard -warn-error -a))\n  (melange.compile_flags (:standard -warn-error -a+106))))\n");
          ("src/dune", "(library\n (name counter)\n (modes melange)\n (libraries nl_rt.mel)\n (preprocess (pps melange.ppx)))\n");
          ( "bin/dune",
            "(melange.emit\n (target out)\n (alias mel)\n (libraries counter)\n (module_systems (es6 mjs))\n (preprocess (pps melange.ppx)))\n" );
          (".ocamlformat", "version = 0.28.1\nprofile = default\nmargin = 80\n");
          ( "counter.opam",
            "opam-version: \"2.0\"\nname: \"counter\"\ndepends: [\n  \"ocaml\" {= \"5.2.0\"}\n  \"dune\" {>= \"3.8\"}\n  \"ocamlformat\" {with-dev-setup & = \"0.28.1\"}\n  \"melange\"\n]\n" ) ];
      (* bin/dune is written without main too *)
      Run.eq ~show (Nl.Dune_gen.melange_project ~name:"counter" ~requires:[] ~has_main:false) files;
      Run.eq ~show:Fun.id
        (List.assoc "src/dune" (Nl.Dune_gen.melange_project ~name:"c" ~requires:[ "melange.js"; "melange-json" ] ~has_main:false))
        "(library\n (name c)\n (modes melange)\n (libraries melange-json melange.js nl_rt.mel)\n (preprocess (pps melange.ppx)))\n";
      Run.eq ~show:Fun.id (Nl.Emit_file.main_ml ~target:mel ~module_name:"Counter") "let () = Counter.main (Nl_rt.Ui.env ())\n";
      Run.eq ~show:Fun.id (Nl.Emit_file.main_ml ~target:ocl ~module_name:"Counter") "let () = Eio_main.run Counter.main\n";
      let src = counter ^ "(fn main ((env : Ui.env)) : unit (Ui.run env (program ())))\n" in
      (match Nl.Driver.check_source ~send:false ~target:mel ~file:"counter.nl" src with
       | Some f, _ ->
           Run.eq (Nl.Emit_file.has_main ~target:mel f) true;
           Run.eq (Nl.Emit_file.has_main ~target:ocl f) false;
           (match Nl.Emit_file.findlib_requires ~target:mel f with
            | Ok l -> Run.eq ~show:showl l []
            | Error _ -> failwith "requires")
       | None, ds -> failwith (String.concat "; " (List.map Nl.Diag.code ds)));
      (* ocaml: the plain native project files *)
      Run.eq ~show:Fun.id (List.assoc "dune-project" (Nl.Dune_gen.project ~name:"counter" ~requires:[] ~has_main:true))
        "(lang dune 3.0)\n\n(name counter)\n";
      Run.eq ~show:Fun.id (List.assoc "dune" (Nl.Dune_gen.project ~name:"counter" ~requires:[] ~has_main:true))
        "(env\n (_\n  (flags (:standard -warn-error -a))))\n");
  Run.register "target-emit: tests dropped" (fun () ->
      let src = "(fn f ((x : int)) : int x)\n(test \"t\" true)\n" in
      let ml t = match Nl.Driver.check_and_emit ~target:t ~file:"t.nl" src with _, Ok o -> o.ml | _, Error () -> failwith "emit" in
      Run.eq (has_sub (ml mel) "Nl_rt.Test.add_unit") false;
      Run.eq (has_sub (ml ocl) "Nl_rt.Test.add_unit") true);
  Run.register "target-emit: req json lib" (fun () ->
      let src = "(fn js ((t : Req.text)) : bool (Option.is_some (Req.json? t)))\n" in
      match Nl.Driver.check_source ~send:false ~target:mel ~file:"t.nl" src with
      | Some f, _ ->
          let req t = match Nl.Emit_file.findlib_requires ~target:t f with Ok l -> l | Error _ -> failwith "requires" in
          Run.eq (List.mem "yojson" (req ocl)) true;
          Run.eq (List.mem "yojson" (req mel)) false
      | None, _ -> failwith "check");
  Run.register "target-emit: refusals" (fun () ->
      let src = "(fn f ((x : int)) : int x)\n" in
      let rc_msg = "`--runtime-checks` emits 63-bit range checks, which have no melange form; drop it under `--target melange`" in
      let mod_msg = "`--module` has no melange form; emit a project with `--out`" in
      let refused (a : Nl.Driver.analysis) = List.filter_map (fun (d : Nl.Diag.t) -> if d.code = "emit/target-unsupported" then Some (d, d.message) else None) a.diags in
      (match Nl.Driver.check_and_emit ~target:mel ~runtime_checks:true ~file:"t.nl" src with
       | a, Error () -> (
           match refused a with
           | [ (d, m) ] -> Run.eq ~show:Fun.id m rc_msg; Run.eq d.primary.path []; Run.eq d.primary.span.start.off 0
           | l -> failwith (Printf.sprintf "%d refusals" (List.length l)))
       | _, Ok _ -> failwith "emitted");
      (match Nl.Driver.check_and_emit ~target:mel ~mode:(Nl.Emit_file.Module { into = "."; allow_runtime = false }) ~file:"t.nl" src with
       | a, Error () -> Run.eq ~show:showl (List.map snd (refused a)) [ mod_msg ]
       | _, Ok _ -> failwith "emitted");
      (* ocaml: both emit *)
      (match Nl.Driver.check_and_emit ~target:ocl ~runtime_checks:true ~file:"t.nl" src with _, Ok _ -> () | _ -> failwith "ocaml rc");
      let exe = Filename.concat (Run.repo_root ()) "nl/_build/default/bin/main.exe" in
      with_tmp [ ("x.nl", "(fn f ((x : int)) : int x)\n(test \"t\" true)\n") ] (fun d ->
          let file = Filename.concat d "x.nl" in
          let argv = [| exe; "test"; "--target"; "melange"; "--format"; "json"; file |] in
          let ((o, _, e) as p) = Unix.open_process_args_full exe argv (Unix.environment ()) in
          let out = In_channel.input_all o in
          ignore (In_channel.input_all e);
          let rc = match Unix.close_process_full p with Unix.WEXITED n -> n | _ -> -1 in
          Run.eq rc 1;
          Run.eq (has_sub out "\"code\":\"emit/target-unsupported\"") true;
          Run.eq (has_sub out "`nl test` runs under the ocaml target; tests are dropped under `--target melange`") true));
  Run.register "target-emit: reserved" (fun () ->
      Run.eq (Nl.Emit_file.module_name_reserved ~target:mel ~file:"js.nl" "Js" <> None) true;
      Run.eq (Nl.Emit_file.module_name_reserved ~target:ocl ~file:"js.nl" "Js" = None) true;
      List.iter
        (fun m -> Run.eq (Nl.Emit_file.module_name_reserved ~target:mel ~file:"x.nl" m <> None) true)
        [ "Nl_rt_core"; "Nl_rt_boundary"; "Nl_rt_req_json"; "Nl_rt_browser_dom"; "Nl_rt_browser_env"; "Js"; "Dom"; "Belt"; "Ui"; "List";
          "Curry"; "Caml"; "Caml_option" ];
      Run.eq (Nl.Emit_file.module_name_reserved ~target:ocl ~file:"curry.nl" "Curry" = None) true;
      Run.eq (Nl.Emit_file.module_name_reserved ~file:"ui.nl" "Ui" <> None) true)

(* nl_rt.mel, the melange runtime generated from Rt_inline's tables, with Boundary (UTF-8 bytes <-> JS
   strings) and Req_json over Js.Json.t; smoke-run under node. *)

let tool_missing () =
  List.find_opt (fun t -> Sys.command (Printf.sprintf "command -v %s >/dev/null 2>&1" t) <> 0) [ "melc"; "node" ]

let with_mel name f =
  match tool_missing () with Some t -> Printf.printf "SKIP mel: %s: %s not on PATH\n" name t | None -> f ()

let install_lib () = Filename.concat (Run.repo_root ()) "nl/_build/install/default/lib"

let write_files d files =
  List.iter
    (fun (p, c) ->
      let p = Filename.concat d p in
      let rec mk d = if not (Sys.file_exists d) then (mk (Filename.dirname d); Sys.mkdir d 0o755) in
      mk (Filename.dirname p);
      Out_channel.with_open_bin p (fun oc -> output_string oc c))
    files

let smoke_main =
  {smoke|module B = Nl_rt.Boundary
module J = Nl_rt.Req_json

let hex s = String.concat " " (List.init (String.length s) (fun i -> Printf.sprintf "%02x" (Char.code s.[i])))
let say s = print_endline (B.to_js s)

let json s =
  let v =
    match J.json_opt s with
    | None -> "None"
    | Some j -> (
        match J.view j with
        | J.Null -> "Null"
        | J.Bool b -> Printf.sprintf "Bool %b" b
        | J.Int n -> Printf.sprintf "Int %d" n
        | J.Float x -> Printf.sprintf "Float %.17g" x
        | J.String b -> Printf.sprintf "String %d" (String.length b)
        | J.List l -> Printf.sprintf "List %d" (List.length l)
        | J.Assoc l -> "Assoc " ^ String.concat "," (List.map fst l))
  in
  say ("json " ^ s ^ " " ^ v)

let () =
  let lone_js = Js.String.fromCharCode 0xD800 in
  let lone = B.of_js lone_js in
  say (Printf.sprintf "lone %d %s" (String.length lone) (hex lone));
  say (Printf.sprintf "lone back %.0f" (Js.String.charCodeAt ~index:0 (B.to_js lone)));
  let e = "h\xc3\xa9\xf0\x9f\x98\x80" in
  let e_js = B.to_js e in
  let r = B.of_js e_js in
  say (Printf.sprintf "emoji %d %b" (String.length r) (r = e));
  List.iter json
    [ "2147483647"; "2147483648"; "-2147483648"; "-2147483649"; "1.0"; "1e400"; "\"h\xc3\xa9\""; "[1,";
      {|{"b":1,"1":2,"b":3}|} ];
  (match J.json_opt "{\"k\":\"\xc3\xa9\"}" with
   | Some j -> say (Printf.sprintf "to_text %d" (String.length (J.to_text j)))
   | None -> say "to_text None");
  say ("now " ^ Nl_rt.Ui.now_to_string 1794182400000.);
  say (Printf.sprintf "round %g %g %g" (Nl_rt.Float.round 2.5) (Nl_rt.Float.round (-2.5)) (Nl_rt.Float.round 0.49999999999999994));
  say ("float " ^ Nl_rt.Pp.to_string Nl_rt.Pp.float (-0.));
  say (Printf.sprintf "req %d" (Nl_rt.Req.length (B.of_js e_js)));
  List.iter
    (fun s -> say (Printf.sprintf "ofs %S %s" s (match Nl_rt.Float.of_string_opt s with None -> "None" | Some x -> Printf.sprintf "Some %g" x)))
    [ "1.5 "; "0b101"; "1_000.5"; "0x1p3" ]
|smoke}

let smoke_expected =
  {|lone 3 ef bf bd
lone back 65533
emoji 7 true
json 2147483647 Int 2147483647
json 2147483648 Float 2147483648
json -2147483648 Int -2147483648
json -2147483649 Float -2147483649
json 1.0 Int 1
json 1e400 None
json "hé" String 3
json [1, None
json {"b":1,"1":2,"b":3} Assoc 1,b
to_text 10
now 2026-11-09T00:00:00.000Z
round 3 -3 0
float -0.
req 7
ofs "1.5 " None
ofs "0b101" None
ofs "1_000.5" Some 1000.5
ofs "0x1p3" Some 8
|}

let run_out argv =
  let ic = Unix.open_process_args_in argv.(0) argv in
  let out = In_channel.input_all ic in
  match Unix.close_process_in ic with Unix.WEXITED 0 -> out | _ -> failwith ("exit non-zero: " ^ out)

let rec files_under d =
  if Sys.is_directory d then List.concat_map (fun n -> files_under (Filename.concat d n)) (Array.to_list (Sys.readdir d)) else [ d ]

let () =
  Run.register "mel: generated core equals the tables" (fun () ->
      with_mel "generated core equals the tables" (fun () ->
          let p = Filename.concat (install_lib ()) "nl_rt/mel/nl_rt_core.ml" in
          if not (Sys.file_exists p) then failwith ("not installed: " ^ p);
          let got = In_channel.with_open_bin p In_channel.input_all in
          if got <> Nl.Rt_inline.melange_text () then failwith "nl_rt_core.ml differs from Rt_inline.melange_text ()"));
  Run.register "mel: smoke" (fun () ->
      with_mel "smoke" (fun () ->
          let d = Testlib.temp_dir "nl-mel" "" in
          let files = Nl.Dune_gen.melange_project ~name:"smoke" ~requires:[] ~has_main:true in
          write_files d (files @ [ ("src/smoke.ml", "let ok = true\n"); ("bin/main.ml", smoke_main) ]);
          (match Nl.Tools.run_build ~alias:"@mel" d with Ok () -> () | Error e -> failwith ("dune build @mel: " ^ e));
          let out = run_out [| "node"; Filename.concat d "_build/default/bin/out/bin/main.mjs" |] in
          Run.eq ~show:Fun.id out smoke_expected));
  (* the cross-target vector. tests/unit/prelude/to-req-json-xtarget.nl pins the
     native encoding of each value (its `xt:` tests, run by nl test in the derive group); here the same texts (the
     last string literal of each `xt:` line) go through the melange decoder of the same type, and the melange
     Json_write.float must print what the native one prints. *)
  Run.register "mel: to-req-json cross-target vector" (fun () ->
      with_mel "to-req-json cross-target vector" (fun () ->
          let nl_file = Filename.concat (Run.repo_root ()) "nl/tests/unit/prelude/to-req-json-xtarget.nl" in
          let lines = String.split_on_char '\n' (In_channel.with_open_bin nl_file In_channel.input_all) in
          let starts p l = String.length l >= String.length p && String.sub l 0 (String.length p) = p in
          let decl = match List.find_opt (starts "(type xt ") lines with Some l -> l | None -> failwith "no (type xt" in
          (* the last nl string literal of the line, unescaped (only escaped quotes and backslashes occur) *)
          let last_lit l =
            let n = String.length l in
            let close = String.rindex l '"' in
            let rec opening i = if l.[i] = '"' && (i = 0 || l.[i - 1] <> '\\') then i else opening (i - 1) in
            let o = opening (close - 1) in
            let b = Buffer.create n in
            let rec go i =
              if i < close then
                if l.[i] = '\\' then (
                  (match l.[i + 1] with '"' | '\\' as c -> Buffer.add_char b c | c -> failwith (Printf.sprintf "escape \\%c" c));
                  go (i + 2))
                else (Buffer.add_char b l.[i]; go (i + 1))
            in
            go (o + 1);
            Buffer.contents b
          in
          let texts = List.map last_lit (List.filter (starts "(test \"xt: ") lines) in
          Run.eq ~show:string_of_int (List.length texts) 5;
          let o = match Nl.Driver.check_and_emit ~target:mel ~file:"xt.nl" (decl ^ "\n") with _, Ok o -> o | _, Error () -> failwith "emit" in
          let floats = [ 0.1; 1.0; -0.0; 1e-7; 1e21; 5e-324; 1.7976931348623157e308; 123456789.125; -2.5e-300; 100.0 ] in
          let main =
            Printf.sprintf
              {m|let say s = print_endline (Nl_rt.Boundary.to_js s)
let fl z = if 1.0 /. z < 0.0 then "-" ^ string_of_float (-. z) else string_of_float z
let () =
  List.iter
    (fun t ->
      match Nl_rt.Req_json.json_opt t with
      | None -> say "parse None"
      | Some j -> (
          match Xt.xt_of_req_json j with
          | Ok v -> say (Printf.sprintf "ok %%d %%d %%s %%d" v.Xt.small v.Xt.big (fl v.Xt.z) v.Xt.amt)
          | Error (`Json_error m) -> say ("error " ^ m)))
    [ %s ];
  List.iter (fun x -> say ("float " ^ Nl_rt.Json_write.float x)) [ %s ];
  (match Nl_rt.Req_json.json_opt {|{"a":[1,2.5,"x\u0001"],"b":4294967296}|} with
  | Some j -> say ("to_out " ^ Nl_rt.Req_json.to_out j)
  | None -> say "to_out None");
  List.iter (fun t -> say (match Nl_rt.Req_json.json_opt t with None -> "nonfinite None" | Some _ -> "nonfinite Some")) [ "[1e400]"; {|{"a":-1e400}|} ]
|m}
              (String.concat "; " (List.map (Printf.sprintf "%S") texts))
              (String.concat "; " (List.map (Printf.sprintf "Float.of_string \"%.17g\"") floats))
          in
          let d = Testlib.temp_dir "nl-mel" "" in
          write_files d (Nl.Dune_gen.melange_project ~name:"xt" ~requires:[] ~has_main:true @ [ ("src/xt.ml", o.ml); ("bin/main.ml", main) ]);
          (match Nl.Tools.run_build ~alias:"@mel" d with Ok () -> () | Error e -> failwith ("dune build @mel: " ^ e));
          let out = run_out [| "node"; Filename.concat d "_build/default/bin/out/bin/main.mjs" |] in
          let native_floats = String.concat "" (List.map (fun x -> "float " ^ Nl_rt.Json_write.float x ^ "\n") floats) in
          Run.eq ~show:Fun.id out
            ({|ok 2147483647 -2147483648 0.5 2147483647
error expected int
error expected int
ok 1 2 0. 0
error expected a decimal with at most 2 fraction digits
|}
            ^ native_floats
            ^ {|to_out {"a":[1,2.5,"x\u0001"],"b":4294967296.0}
nonfinite None
nonfinite None
|})));
  Run.register "mel: build error" (fun () ->
      with_mel "build error" (fun () ->
          let src = "(fn f ((x : int)) : int x)\n" in
          let a, o = match Nl.Driver.check_and_emit ~target:mel ~file:"bad.nl" src with a, Ok o -> (a, o) | _, Error () -> failwith "emit" in
          let d = Testlib.temp_dir "nl-mel" "" in
          let orig = Filename.concat d "x.ml" in
          write_files d
            (Nl.Dune_gen.melange_project ~name:"bad" ~requires:[] ~has_main:false
            @ [ ("src/bad.ml", o.ml); ("src/x.ml", "let a = 1\n\nlet b = (1 +\n"); ("x.ml", "let a = 1\n\nlet b = (1 +\n") ]);
          match Nl.Tools.run_build ~alias:"@mel" d with
          | Ok () -> failwith "built"
          | Error out ->
              let dg = Nl.Tools.ocaml_error_of_build ~siblings:[ ("x.ml", orig) ] ~ml_file:"bad.ml" ~map:o.map ~core:a.core ~file:"bad.nl" out in
              Run.eq ~show:Fun.id dg.code "emit/ocaml-error";
              Run.eq ~show:Fun.id dg.primary.span.file orig;
              (* the build reports [File "src/x.ml", line 4, characters 0-0:] then [Error: Syntax error] (end of input) *)
              Run.eq ~show:string_of_int dg.primary.span.start.line 4;
              Run.eq ~show:Fun.id dg.message (Printf.sprintf "OCaml rejected %s, line 4: Error: Syntax error" orig)));
  (* melange.js exposes its runtime modules unwrapped (Curry, Caml, every Caml_ name), so a file
     named like one passes check and emit but fails the build; the static list is every .cmj of melc -where *)
  Run.register "mel: reserved names are the installed runtime's modules" (fun () ->
      with_mel "reserved names are the installed runtime's modules" (fun () ->
          let ic = Unix.open_process_args_in "melc" [| "melc"; "-where" |] in
          let where = String.trim (In_channel.input_all ic) in
          ignore (Unix.close_process_in ic);
          let installed =
            List.concat_map
              (fun d ->
                List.filter_map
                  (fun f -> if Filename.check_suffix f ".cmj" then Some (String.capitalize_ascii (Filename.chop_suffix f ".cmj")) else None)
                  (Array.to_list (Sys.readdir d)))
              (String.split_on_char ':' where)
          in
          let sorted l = List.sort_uniq compare l in
          Run.eq ~show:showl (sorted Nl.Emit_file.melange_runtime_module_names) (sorted installed);
          List.iter
            (fun m ->
              Run.eq (Nl.Emit_file.module_name_reserved ~target:mel ~file:"x.nl" m <> None) true;
              Run.eq (Nl.Emit_file.module_name_reserved ~target:ocl ~file:"x.nl" m = None) true)
            [ "Curry"; "Caml"; "Caml_option"; "Js__Js_json" ]));
  Run.register "mel: no mel.raw" (fun () ->
      let root = Run.repo_root () in
      List.iter
        (fun sub ->
          let d = Filename.concat root sub in
          if Sys.file_exists d then
            List.iter (fun f -> if has_sub (In_channel.with_open_bin f In_channel.input_all) "mel.raw" then failwith ("mel.raw in " ^ f)) (files_under d))
        [ "nl/rt/mel"; "nl/prelude" ]);
  Run.register "target-emit: opam depends deduped" (fun () ->
      let opam = List.assoc "c.opam" (Nl.Dune_gen.melange_project ~name:"c" ~requires:[ "melange.js" ] ~has_main:false) in
      Run.eq ~show:Fun.id opam
        "opam-version: \"2.0\"\nname: \"c\"\ndepends: [\n  \"ocaml\" {= \"5.2.0\"}\n  \"dune\" {>= \"3.8\"}\n  \"ocamlformat\" {with-dev-setup & = \"0.28.1\"}\n  \"melange\"\n]\n")
