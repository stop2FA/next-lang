(* Prelude conformance: every .nli item is re-declared with its own type against its OCaml
   spelling; the OCaml build of that file fails if a .nli lies about a type. *)

let rec items path (m : Nl.Env.modenv) : (string list * string * Nl.Env.value_info) list =
  List.concat_map
    (fun n ->
      match (Hashtbl.find_opt m.values n, Hashtbl.find_opt m.modules n) with
      | Some v, _ -> [ (path, n, v) ]
      | None, Some sub -> items (path @ [ n ]) sub
      | None, None -> [])
    m.order

let () =
  Run.register "prelude: every .nli item type-checks against its OCaml definition" (fun () ->
      let root = Nl.Env.prelude () in
      let all =
        List.concat_map
          (fun n -> match Hashtbl.find_opt root.modules n with Some sub -> items [ n ] sub | None -> [])
          root.order
      in
      (* the query constructors take their text as a literal at the call (sql/non-literal refuses a bare
         reference), so they are not re-declared here (nor are Mssql's three); every call of them in the sql
         tests is emitted against the same shim; a (target melange) item has no native shim
         (Ui.run, Ui.query, ..), so it is not re-declared either; Ui.el, Ui.attr and Ui.data are
         literal-only items checked by Ui_check; their shim types are covered by the ui examples' e2e builds *)
      let all =
        List.filter
          (fun (p, n, (v : Nl.Env.value_info)) ->
            n.[String.length n - 1] <> '!'
            && (not ((p = [ "Sql" ] || p = [ "Mssql" ]) && (n = "read-query" || n = "write-query" || n = "batch-query" || n = "read-batch-query" || n = "read-flat-query")))
            && (not (p = [ "Ui" ] && (n = "el" || n = "attr" || n = "data")))
            (* Route.make takes its pattern as a literal at the call (route/non-literal); the route tests
               and the routes e2e emit every call of it against the same shim *)
            && (not (p = [ "Route" ] && n = "make"))
            (* Regex.of-text and of-text-with take their pattern as a literal at the call
               (regex/non-literal); the regex.nli examples and the regex-rt tests cover their shims *)
            && (not (p = [ "Regex" ] && (n = "of-text" || n = "of-text-with")))
            (* Https.origin, with-header and with-secret-header take a literal argument 1 at the call
               (https/non-literal-origin, https/non-literal-header); the https.nli examples and https-rt cover their shims *)
            && (not (p = [ "Https" ] && (n = "origin" || n = "with-header" || n = "with-secret-header")))
            && not (List.mem (Nl.Nli.Target "melange") v.attrs))
          all
      in
      Run.eq (List.length all > 150) true;
      let src =
        String.concat "\n"
          (List.mapi
             (fun i (p, n, (v : Nl.Env.value_info)) ->
               Printf.sprintf "(val check-%d : %s %s)" i
                 (Nl.Ty.to_string (Nl.Ty.instantiate 1 v.scheme))
                 (String.concat "." (p @ [ n ])))
             all)
        ^ "\n"
      in
      (* the installed nl_rt, from (deps (package nl_rt)): _build/install/default/lib *)
      let lib = Filename.concat (Sys.getcwd ()) "../../../install/default/lib" in
      if not (Sys.file_exists (Filename.concat lib "nl_rt/META")) then failwith ("installed nl_rt not found in " ^ lib);
      Unix.putenv "NL_RT_LIB" lib;
      let dir = Testlib.temp_dir "nl_prelude" "" in
      let file = Filename.concat dir "conform.nl" in
      Out_channel.with_open_bin file (fun oc -> output_string oc src);
      let out = Filename.concat dir "out" in
      (* send off: the vals re-declare each item at its plain type, so a (sendable a) instantiated at a
         rigid variable is local there *)
      let opts : Nl.Driver.opts =
        { (Nl.Driver.default_opts ()) with
          format = Text; max_diagnostics = 100; deterministic = true; runtime_checks = true; refine = false; send = false }
      in
      let code = Nl.Tools.emit_file opts ~out:(Some out) ~build:false ~name:None file in
      if code <> 0 then failwith (Printf.sprintf "nl emit failed (exit %d); program kept at %s" code file);
      match Nl.Tools.run_build out with
      | Ok () -> ()
      | Error o -> failwith ("OCaml rejected the prelude conformance program (" ^ out ^ "):\n" ^ o))
let init () = ()

let () =
  Run.register "prelude: List, String and compare tests run under nl test" (fun () ->
      let root = Run.repo_root () in
      let exe = Filename.concat root "nl/_build/default/bin/main.exe" in
      let file = Filename.concat root "nl/tests/unit/prelude/additions.nl" in
      let argv = [| exe; "test"; "--seed"; "1"; "--format"; "json"; file |] in
      let ((o, _, e) as p) = Unix.open_process_args_full exe argv (Unix.environment ()) in
      let out = In_channel.input_all o and err = In_channel.input_all e in
      let code = match Unix.close_process_full p with Unix.WEXITED n -> n | _ -> -1 in
      if code <> 0 then failwith (Printf.sprintf "nl test exited %d:\n%s%s" code out err);
      Run.contains out {|"passed":7|};
      Run.contains out {|"failed":0|});
  let codes s = Testlib.codes s in
  Run.register "prelude: compare is refused where = is" (fun () ->
      let show = String.concat "," in
      Run.eq ~show (codes "(fn f ((a : (array int))) : int (compare a a))") [ "type/not-comparable" ];
      Run.eq ~show (codes "(fn g ((f : (-> int int))) : int (compare f f))") [ "type/not-comparable" ]);
  Run.register "prelude: compare does not rename a user compare" (fun () ->
      List.iter
        (fun (f, def) ->
          let o =
            match Nl.Emit_file.file (Testlib.tast_file ~name:"t" f) with
            | Ok o -> o
            | Error ds -> failwith (Nl.Diag.code (List.hd ds))
          in
          Run.contains o.ml def;
          Run.fails (fun () -> Run.contains o.ml "compare_"))
        [ ("(fn compare ((a : int) (b : int)) : int (- a b))\n(fn sorted ((l : (list int))) : (list int) (List.sort compare l))\n",
           "let compare");
          ("(fn compare ((a : (list int)) (b : (list int))) : int\n  (match (tuple a b)\n    ((tuple [] []) 0)\n    ((tuple [] _) -1)\n    ((tuple _ []) 1)\n    ((tuple (:: x xs) (:: y ys)) (if (= x y) (compare xs ys) (- x y)))))\n",
           "let rec compare") ])

(* Float.log/tan/cos/is_finite/to_int/to_fixed and the ambient prerr_endline *)
let () =
  Run.register "prelude: interop float additions emit as Stdlib" (fun () ->
      let src =
        "(fn f ((x : float)) : unit\n\
        \  (let ((a (Float.log x)) (b (Float.tan x)) (c (Float.cos x)) (d (Float.is_finite x)) (e (Float.to_int x))\n\
        \        (g (Float.to_fixed 6 x)))\n\
        \    (prerr_endline \"x\")))"
      in
      let o =
        match Nl.Emit_file.file (Testlib.tast_file ~name:"t" src) with
        | Ok o -> o
        | Error ds -> failwith (Nl.Diag.code (List.hd ds))
      in
      List.iter (Run.contains o.ml)
        [ "Float.log x"; "Float.tan x"; "Float.cos x"; "Float.is_finite x"; "Float.to_int x";
          "Nl_rt.Float.to_fixed 6 x"; {|prerr_endline "x"|} ]);
  Run.register "prelude: Float.to_fixed is %f" (fun () ->
      Run.eq (Nl_rt.Float.to_fixed 6 1.5) "1.500000";
      List.iter
        (fun x -> Run.eq (Nl_rt.Float.to_fixed 6 x) (Printf.sprintf "%f" x))
        [ -12.345678; 3.25; 0.; 7.123456789012345 ]);
  Run.register "prelude: prerr_endline is ambient" (fun () ->
      let src = {|(fn f () : unit (prerr_endline "x"))|} in
      let show = String.concat "," in
      Run.eq ~show (Testlib.codes src) [];
      Run.eq ~show (Testlib.codes ~strict:true src) [ "type/ambient" ]);
  Run.register "prelude: module mode inlines to_fixed" (fun () ->
      let d = Testlib.temp_dir "nl-prelude-mod" "" in
      Out_channel.with_open_bin (Filename.concat d "m.nl") (fun oc ->
          output_string oc
            "(sig M (val show : (-> float string)) (val l : (-> float float)))\n\
             (fn show ((x : float)) : string (Float.to_fixed 6 x))\n\
             (fn l ((x : float)) : float (Float.log x))\n");
      Sys.mkdir (Filename.concat d "into") 0o755;
      let exe = Filename.concat (Run.repo_root ()) "nl/_build/default/bin/main.exe" in
      let log = Filename.concat d "log" in
      let cmd =
        Filename.quote_command exe
          [ "emit"; "--no-refine"; "--deterministic"; "--module"; "m.nl"; "--into"; "into"; "--format"; "text" ]
          ~stdout:log ~stderr:log
      in
      let code = Sys.command (Printf.sprintf "cd %s && %s" (Filename.quote d) cmd) in
      let out = In_channel.with_open_bin log In_channel.input_all in
      if code <> 0 then failwith (Printf.sprintf "nl emit --module exited %d:\n%s" code out);
      let ml = In_channel.with_open_bin (Filename.concat d "into/m.ml") In_channel.input_all in
      Run.contains ml "module Nl_rt = struct";
      Run.contains ml "module Float = struct";
      Run.contains ml "Float.log x";
      let lacks s = Run.fails (fun () -> Run.contains ml s) in
      lacks "runtime-needed";
      lacks "nl_rt";
      Run.fails (fun () -> Run.contains out "runtime-needed"))

(* Outcome.t's shape and the types of its three functions *)
let () =
  Run.register "prelude: Outcome shape" (fun () ->
      let root = Nl.Env.prelude () in
      let m = Hashtbl.find root.modules "Outcome" in
      let d = Hashtbl.find m.types "t" in
      Run.eq (d.tdef = `Variant [ "Done"; "Refused"; "Unknown" ]) true;
      Run.eq (List.length d.tparams) 2;
      Run.eq d.tshim (Some "Nl_rt.Outcome.t");
      let ty n = Nl.Ty.to_string (Nl.Ty.instantiate 1 (Hashtbl.find m.values n).scheme) in
      Run.eq ~show:Fun.id (ty "map") "(-> (-> a b) (Outcome.t a c) (Outcome.t b c))";
      Run.eq ~show:Fun.id (ty "bind") "(-> (Outcome.t a b) (-> a (Outcome.t c b)) (Outcome.t c b))";
      Run.eq ~show:Fun.id (ty "to-result") "(-> (Outcome.t a b) (result a (| (Refused b) (Unknown b))))";
      let k = Hashtbl.find (Hashtbl.find root.modules "Idem").types "key" in
      Run.eq (k.tdef = `Abstract && k.tshim = Some "string") true)

let is_ident c = (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || (c >= '0' && c <= '9') || c = '_' || c = '-' || c = '.'

(* the same conformance program under --target melange, against nl_rt.mel:
   every item the melange target allows (Target_check.refused_value is None: (target melange) items such as
   Ui.run, Ui.query, Ui.hash and Ui.storage-get included, refused modules and (target ocaml) items left out),
   still without Ui.el/attr/data; built with @mel, whose root dune makes warning 106 (an unpolyfilled
   primitive) an error. Skips without melc or node on PATH. *)
let () =
  Run.register "prelude: every melange-allowed item type-checks against nl_rt.mel" (fun () ->
      match List.find_opt (fun t -> Sys.command (Printf.sprintf "command -v %s >/dev/null 2>&1" t) <> 0) [ "melc"; "node" ] with
      | Some t -> Printf.printf "SKIP prelude: melange conformance: %s not on PATH\n" t
      | None ->
          let written_refused ty =
            List.exists
              (fun (m, _) ->
                let m = m ^ "." in
                let lm = String.length m in
                let rec at i = i + lm <= String.length ty && (String.sub ty i lm = m && (i = 0 || not (is_ident ty.[i - 1])) || at (i + 1)) in
                at 0)
              Nl.Target_check.melange_modules
          in
          let root = Nl.Env.prelude () in
          let all =
            List.concat_map
              (fun n -> match Hashtbl.find_opt root.modules n with Some sub -> items [ n ] sub | None -> [])
              root.order
          in
          let all =
            List.filter
              (fun (p, n, (v : Nl.Env.value_info)) ->
                n.[String.length n - 1] <> '!'
                && (not (p = [ "Sql" ] && (n = "read-query" || n = "write-query")))
                && (not (p = [ "Ui" ] && (n = "el" || n = "attr" || n = "data")))
                (* Route.make is literal-only, as above; routes-client emits it under melange *)
                && (not (p = [ "Route" ] && n = "make"))
                && Nl.Target_check.refused_value ~target:Nl.Target.Melange p n v = None)
              all
          in
          (* allowed items whose type names a refused module: every pp-* (Format.formatter) and, of the modules
             available under melange (Decimal, Instant, Duration, Date, Tz, Datetime, Idem), every *-to/of-yojson,
             *-to/of-sexp, gen-* and *-to/of-sql (Yojson, Sexp, Gen, Sql); a melange program cannot write those
             types, so it cannot use them. The test lists the excluded set in full (77 names, Deploy.pp-error
             and Digest.pp-t among them), so it cannot grow silently. *)
          let typed_refused (_, _, (v : Nl.Env.value_info)) = written_refused (Nl.Ty.to_string (Nl.Ty.instantiate 1 v.scheme)) in
          let excluded = List.map (fun (p, n, _) -> String.concat "." (p @ [ n ])) (List.filter typed_refused all) in
          Run.eq ~show:(String.concat ", ") (List.sort compare excluded)
            [
              "Date.gen-t"; "Date.gen-weekday"; "Date.pp-t"; "Date.pp-weekday"; "Date.t-of-sexp"; "Date.t-of-sql";
              "Date.t-of-yojson"; "Date.t-to-sexp"; "Date.t-to-sql"; "Date.t-to-yojson"; "Date.weekday-of-sexp";
              "Date.weekday-of-sql"; "Date.weekday-of-yojson"; "Date.weekday-to-sexp"; "Date.weekday-to-sql";
              "Date.weekday-to-yojson"; "Datetime.pp-t"; "Decimal.bp-of-sexp"; "Decimal.bp-of-sql"; "Decimal.bp-of-yojson";
              "Decimal.bp-to-sexp"; "Decimal.bp-to-sql"; "Decimal.bp-to-yojson"; "Decimal.cents-of-sexp";
              "Decimal.cents-of-sql"; "Decimal.cents-of-yojson"; "Decimal.cents-to-sexp"; "Decimal.cents-to-sql";
              "Decimal.cents-to-yojson"; "Decimal.gen-bp"; "Decimal.gen-cents"; "Decimal.gen-micros"; "Decimal.gen-pnl";
              "Decimal.gen-ticks"; "Decimal.micros-of-sexp"; "Decimal.micros-of-sql"; "Decimal.micros-of-yojson";
              "Decimal.micros-to-sexp"; "Decimal.micros-to-sql"; "Decimal.micros-to-yojson"; "Decimal.pnl-of-sexp";
              "Decimal.pnl-of-sql"; "Decimal.pnl-of-yojson"; "Decimal.pnl-to-sexp"; "Decimal.pnl-to-sql";
              "Decimal.pnl-to-yojson"; "Decimal.pp-bp"; "Decimal.pp-cents"; "Decimal.pp-micros"; "Decimal.pp-pnl";
              "Decimal.pp-ticks"; "Decimal.ticks-of-sexp"; "Decimal.ticks-of-sql"; "Decimal.ticks-of-yojson";
              "Decimal.ticks-to-sexp"; "Decimal.ticks-to-sql"; "Decimal.ticks-to-yojson"; "Deploy.pp-error"; "Digest.pp-t"; "Duration.gen-t";
              "Duration.pp-t"; "Duration.t-of-sexp"; "Duration.t-of-yojson"; "Duration.t-to-sexp"; "Duration.t-to-yojson";
              "Html.pp-t"; "Idem.pp-key"; "Instant.gen-t"; "Instant.pp-t"; "Instant.t-of-sexp"; "Instant.t-of-sql";
              "Instant.t-of-yojson"; "Instant.t-to-sexp"; "Instant.t-to-sql"; "Instant.t-to-yojson"; "Tz.pp-t"; "Url.pp-t" ];
          let all = List.filter (fun i -> not (typed_refused i)) all in
          let has p n = List.exists (fun (p', n', _) -> p' = p && n' = n) all in
          Run.eq (List.length all > 150, has [ "Ui" ] "query", has [ "Ui" ] "run", has [ "Eio" ] "Stdenv.stdout") (true, true, true, false);
          (* Bounded is allowed under melange, ttl included, with the stamp from Ui.to-stamp *)
          Run.eq (has [ "Bounded"; "Cache" ] "make", has [ "Bounded"; "Queue" ] "pop?", has [ "Ui" ] "to-stamp", has [ "Eio"; "Mono" ] "to-stamp")
            (true, true, true, false);
          (* Stream (needs Eio) and Lazy (Stdlib.Mutex) have no melange form *)
          Run.eq (has [ "Stream" ] "make", has [ "Stream" ] "try-add?", has [ "Lazy" ] "cell", has [ "Lazy" ] "force") (false, false, false, false);
          (* the modules available under melange are in, their per-item refusals out *)
          Run.eq
            (has [ "Ui" ] "instant", has [ "Instant" ] "parse?", has [ "Datetime" ] "in-zone", has [ "Hash" ] "fold-int", has [ "Idem" ] "of-parts")
            (true, true, true, true, true);
          Run.eq (has [ "Instant" ] "to-unix-us", has [ "Duration" ] "of-us", has [ "Decimal" ] "notional", has [ "Duration" ] "to-ms") (false, false, false, true);
          (* the Intl zones are melange items, so they are in the set *)
          Run.eq (has [ "Ui" ] "local-zone?", has [ "Ui" ] "zone?") (true, true);
          (* the table, settings and readers are target-neutral; select reads the environment *)
          Run.eq (has [ "Deploy" ] "table", has [ "Deploy" ] "prod-settings", has [ "Deploy" ] "name-of", has [ "Deploy" ] "host", has [ "Deploy" ] "select")
            (true, true, true, true, false);
          let src =
            String.concat "\n"
              (List.mapi
                 (fun i (p, n, (v : Nl.Env.value_info)) ->
                   Printf.sprintf "(val check-%d : %s %s)" i
                     (Nl.Ty.to_string (Nl.Ty.instantiate 1 v.scheme))
                     (String.concat "." (p @ [ n ])))
                 all)
            ^ "\n"
            (* and a use of them: a weighted Fifo cache with a ttl, stamped by Ui.to-stamp, and a queue *)
            ^ "(fn bounded-use ((t : Ui.now)) : (tuple (option string) int)\n\
              \  (let ((now (Ui.to-stamp t))\n\
              \        (c (Bounded.Cache.make ~cap:4 ~policy:Bounded.Fifo ~weight:(lambda ((s : string)) (String.length s)) ~max_weight:64 ~ttl_ms:10 ()))\n\
              \        (q (Bounded.Queue.make ~cap:2)))\n\
              \    (match (Bounded.Cache.add c ~now \"k\" \"v\")\n\
              \      (Bounded.Stored\n\
              \        (do (Bounded.Cache.sweep c ~now)\n\
              \            (match (Bounded.Queue.push q (Bounded.Cache.weight c))\n\
              \              (Bounded.Pushed (tuple (Bounded.Cache.find? c ~now \"k\") (Option.value (Bounded.Queue.pop? q) 0)))\n\
              \              (Bounded.Full (tuple None (Bounded.Queue.length q))))))\n\
              \      (Bounded.Too-heavy (tuple None (Bounded.Cache.length c))))))\n"
            (* of-req-json over Time and Decimal fields, and derive hash *)
            ^ "(type stamped (record (at : Instant.t) (amount : Decimal.cents) (span : Duration.t) (day : Date.t) (pnl : Decimal.pnl)) (derive of-req-json))\n\
               (type keyed (record (kn : int) (ks : string) (kat : Instant.t) (kt : Req.text) (kc : Decimal.cents) (kd : Duration.t)) (derive eq hash))\n\
               (fn decode ((t : Req.text)) : (option stamped) (match (Req.json? t) ((Some j) (Result.to_option (stamped-of-req-json j))) (None None)))\n\
               (fn key ((k : keyed)) : int (hash-keyed k))\n"
          in
          let dir = Testlib.temp_dir "nl_prelude_mel" "" in
          let file = Filename.concat dir "conform.nl" in
          Out_channel.with_open_bin file (fun oc -> output_string oc src);
          let out = Filename.concat dir "out" in
          let opts : Nl.Driver.opts =
            { (Nl.Driver.default_opts ()) with
              format = Text; max_diagnostics = 100; deterministic = true; runtime_checks = false; refine = false; send = false;
              target = Nl.Target.Melange }
          in
          let code = Nl.Tools.emit_file opts ~out:(Some out) ~build:false ~name:None file in
          if code <> 0 then failwith (Printf.sprintf "nl emit --target melange failed (exit %d); program kept at %s" code file);
          match Nl.Tools.run_build ~alias:"@mel" out with
          | Ok () -> ()
          | Error o -> failwith ("melc rejected the melange prelude conformance program (" ^ out ^ "):\n" ^ o))

(* Bounded under refinement. Cache.make, with the polymorphic v of ?weight, is not
   refine/unsupported: the plain, weighted and mutex-held caches check clean with refinement
   on, and each refined bound refuses 0 *)
let () =
  Run.register "prelude: Bounded checks under refinement" (fun () ->
      if Sys.command "command -v z3 >/dev/null 2>&1" <> 0 then print_endline "SKIP prelude: Bounded refine: z3 not on PATH"
      else begin
        let dir = Testlib.temp_file "nlbounded" "" in
        Sys.remove dir;
        Sys.mkdir dir 0o755;
        let old = Sys.getenv_opt "XDG_CACHE_HOME" in
        Unix.putenv "XDG_CACHE_HOME" dir;
        Fun.protect ~finally:(fun () -> Unix.putenv "XDG_CACHE_HOME" (Option.value old ~default:"")) (fun () ->
            let show = String.concat "," in
            let all src = List.map Nl.Diag.code (Nl.Diag.sort (snd (Nl.Driver.check_source ~refine:true ~file:"test.nl" src))) in
            let clean src =
              Run.eq ~show (Testlib.refine_codes src) [];
              Run.eq ~show (List.filter (fun c -> not (List.mem c Testlib.gate_codes)) (all src)) []
            in
            let mk args = Printf.sprintf "(fn mk ((_ : unit)) : (Bounded.Cache.t string string)\n  (Bounded.Cache.make %s ()))\n" args in
            clean (mk "~cap:4");
            clean (mk "~cap:4 ~policy:Bounded.Fifo ~weight:(lambda ((s : string)) (String.length s)) ~max_weight:64 ~ttl_ms:10");
            clean
              "(val cache : (mutex (Bounded.Cache.t string string))\n\
              \  (Mutex.new (lambda ((_ : unit)) (Bounded.Cache.make ~cap:64 ~weight:(lambda ((s : string)) (String.length s)) ~ttl_ms:1000 ()))))\n\
               (fn get ((now : Bounded.stamp) (k : string)) : (option string)\n\
              \  (Mutex.with_lock cache (lambda (c) (Bounded.Cache.find? c ~now k))))\n";
            List.iter
              (fun args -> Run.eq ~show (Testlib.refine_codes (mk args)) [ "refine/precondition" ])
              [ "~cap:0"; "~cap:4 ~max_weight:0"; "~cap:4 ~ttl_ms:0" ];
            Run.eq ~show
              (Testlib.refine_codes "(fn mk ((_ : unit)) : (Bounded.Queue.t int)\n  (Bounded.Queue.make ~cap:0))\n")
              [ "refine/precondition" ])
      end);
  (* the refined Eio items check clean at a positive bound and refuse 0 *)
  Run.register "prelude: Eio state items under refinement" (fun () ->
      if Sys.command "command -v z3 >/dev/null 2>&1" <> 0 then print_endline "SKIP prelude: Eio refine: z3 not on PATH"
      else begin
        let dir = Testlib.temp_file "nleio" "" in
        Sys.remove dir;
        Sys.mkdir dir 0o755;
        let old = Sys.getenv_opt "XDG_CACHE_HOME" in
        Unix.putenv "XDG_CACHE_HOME" dir;
        Fun.protect ~finally:(fun () -> Unix.putenv "XDG_CACHE_HOME" (Option.value old ~default:"")) (fun () ->
            let show = String.concat "," in
            let sem n = Printf.sprintf "(fn mk ((_ : unit)) : Eio.sem\n  (Eio.Semaphore.make %d))\n" n in
            let load n = Printf.sprintf "(fn ld ((p : Eio.path)) : (result string Eio.Path.read-error)\n  (Eio.Path.load-max p ~max:%d))\n" n in
            let stream n = Printf.sprintf "(fn mk ((_ : unit)) : (Stream.t int)\n  (Stream.make %d))\n" n in
            let flight n = Printf.sprintf "(fn mk ((_ : unit)) : (Eio.Flight.t string int string)\n  (Eio.Flight.make ~cap:%d ()))\n" n in
            let mutex n = Printf.sprintf "(val m : (mutex int) (Mutex.new ~level:%d (lambda ((_ : unit)) 0)))\n" n in
            List.iter
              (fun (mk, expect) ->
                Run.eq ~show (Testlib.refine_codes (mk 1)) [];
                Run.eq ~show (Testlib.refine_codes (mk 0)) [ expect ])
              [ (sem, "refine/precondition"); (load, "refine/precondition"); (stream, "refine/precondition"); (flight, "refine/precondition"); (mutex, "refine/precondition") ])
      end)

(* Eio.Disk under refinement *)
let () =
  Run.register "prelude: Eio.Disk items under refinement" (fun () ->
      if Sys.command "command -v z3 >/dev/null 2>&1" <> 0 then print_endline "SKIP prelude: Eio.Disk refine: z3 not on PATH"
      else begin
        let dir = Testlib.temp_file "nldisk" "" in
        Sys.remove dir;
        Sys.mkdir dir 0o755;
        let old = Sys.getenv_opt "XDG_CACHE_HOME" in
        Unix.putenv "XDG_CACHE_HOME" dir;
        Fun.protect ~finally:(fun () -> Unix.putenv "XDG_CACHE_HOME" (Option.value old ~default:"")) (fun () ->
            let show = String.concat "," in
            let mk args = Printf.sprintf "(fn mk ((d : Eio.path)) : (result Eio.Disk.t string)\n  (Eio.Disk.make ~dir:d %s ()))\n" args in
            Run.eq ~show (Testlib.refine_codes (mk "~max_bytes:100")) [];
            Run.eq ~show (Testlib.refine_codes (mk "~max_bytes:100 ~max_files:3")) [];
            Run.eq ~show (Testlib.refine_codes (mk "~max_bytes:100 ?policy:Bounded.Fifo")) [];
            Run.eq ~show (Testlib.refine_codes (mk "~max_bytes:0")) [ "refine/precondition" ];
            Run.eq ~show (Testlib.refine_codes (mk "~max_bytes:100 ~max_files:0")) [ "refine/precondition" ];
            Run.eq ~show
              (Testlib.refine_codes
                 "(fn p ((d : Eio.Disk.t)) : int\n\
                 \  (match (Eio.Disk.put d \"k\" \"v\")\n\
                 \    ((Ok Stored) (+ (Eio.Disk.length d) (Eio.Disk.bytes d)))\n\
                 \    ((Ok Too-heavy) 0)\n\
                 \    ((Error e) (String.length e))))\n")
              [])
      end)

(* Quota under refinement: a positive limit, a non-negative spend, remaining >= 0 *)
let () =
  Run.register "prelude: quota.nli checks" (fun () ->
      let show = String.concat "," in
      Run.eq ~show (Testlib.codes "(fn f ((q : Quota.t)) : int (+ (Quota.remaining q) (Quota.limit q)))\n") [];
      if Sys.command "command -v z3 >/dev/null 2>&1" <> 0 then print_endline "SKIP prelude: Quota refine: z3 not on PATH"
      else begin
        let dir = Testlib.temp_file "nlquota" "" in
        Sys.remove dir;
        Sys.mkdir dir 0o755;
        let old = Sys.getenv_opt "XDG_CACHE_HOME" in
        Unix.putenv "XDG_CACHE_HOME" dir;
        Fun.protect ~finally:(fun () -> Unix.putenv "XDG_CACHE_HOME" (Option.value old ~default:"")) (fun () ->
            let mk n = Printf.sprintf "(fn mk ((_ : unit)) : Quota.t (Quota.make ~limit:%d))\n" n in
            Run.eq ~show (Testlib.refine_codes (mk 5)) [];
            Run.eq ~show (Testlib.refine_codes (mk 0)) [ "refine/precondition" ];
            Run.eq ~show (Testlib.refine_codes "(fn sp ((q : Quota.t)) : Quota.spent (Quota.spend q 0))\n") [];
            Run.eq ~show (Testlib.refine_codes "(fn sp ((q : Quota.t)) : Quota.spent (Quota.spend q -1))\n") [ "refine/precondition" ];
            Run.eq ~show
              (Testlib.refine_codes
                 "(fn left ((q : Quota.t)) : {r : int | (>= r 0)} (Quota.remaining q))\n\
                  (fn cap ((q : Quota.t)) : {n : int | (> n 0)} (Quota.limit q))\n\
                  (fn again ((q : Quota.t)) : unit (Quota.reset q))\n")
              [])
      end)

(* par.nli's with_pool names Eio.env, so eio.nli loads first *)
let () =
  Run.register "prelude: eio.nli loads before par.nli, whose with_pool takes Eio.env" (fun () ->
    let names = List.map fst Nl.Nli.prelude_files in
    let index n = let rec go i = function [] -> failwith ("no prelude " ^ n) | x :: t -> if x = n then i else go (i + 1) t in go 0 names in
    Run.eq (index "Eio" < index "Par") true;
    let par = List.assoc "Par" Nl.Nli.prelude_files in
    Run.eq (match Str.search_forward (Str.regexp_string "(val with_pool : (-> Eio.env") par 0 with _ -> true | exception Not_found -> false) true)
