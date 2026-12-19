(* Source and Out, the I/O seams for serve. *)
open Nl

let sha s = Digestif.SHA256.(to_hex (digest_string s))
let sl l = "[" ^ String.concat ";" l ^ "]"
let write p s = Out_channel.with_open_bin p (fun oc -> output_string oc s)
let pr (n, s) = Printf.sprintf "(%d,%S)" n s

(* A fresh tmp dir (absolute path); removed afterwards with any overlays [f] registered via [ov]. *)
let in_tmp f =
  let d = Filename.concat (Filename.get_temp_dir_name ()) (Printf.sprintf "nlserve%d_%d" (Unix.getpid ()) (Random.bits ())) in
  Sys.mkdir d 0o755;
  let overlays = ref [] in
  let ov p t = overlays := p :: !overlays; Source.set_overlay p t in
  let rec rm p =
    if Sys.is_directory p then (Array.iter (fun e -> rm (Filename.concat p e)) (Sys.readdir p); Sys.rmdir p) else Sys.remove p
  in
  Fun.protect
    ~finally:(fun () -> List.iter Source.remove_overlay !overlays; try rm d with _ -> ())
    (fun () -> f d ov)

let z3_available () = Sys.command "command -v z3 >/dev/null 2>&1" = 0

let tmp_dir () =
  let f = Testlib.temp_file "nlz3" "" in
  Sys.remove f;
  Sys.mkdir f 0o755;
  f

(* Run [f] with a live solver and a fresh (cold) proof cache; always stops z3. *)
let with_solver f =
  if not (z3_available ()) then Out.print_endline "  (skipped: z3 not on PATH)"
  else
    let old = Sys.getenv_opt "XDG_CACHE_HOME" in
    Unix.putenv "XDG_CACHE_HOME" (tmp_dir ());
    Fun.protect
      ~finally:(fun () -> Unix.putenv "XDG_CACHE_HOME" (Option.value old ~default:""))
      (fun () ->
        match Solver.start () with
        | Error `Missing -> failwith "z3 missing"
        | Ok s -> Fun.protect (fun () -> f s) ~finally:(fun () -> Solver.stop s))

let fixture n = Filename.concat (Run.repo_root ()) ("nl/tests/unit/serve/" ^ n)

let init () =
  Run.register "serve: source: normalise" (fun () ->
      let n = Source.normalise in
      let base = n "." in
      Run.eq ~show:Fun.id (n "a.nl") (Filename.concat base "a.nl");
      Run.eq ~show:Fun.id (n "./a.nl") (n "a.nl");
      Run.eq ~show:Fun.id (n (base ^ "/a.nl")) (n "a.nl");
      Run.eq ~show:Fun.id (n "x/../a.nl") (n "a.nl");
      Run.eq ~show:Fun.id (n "/a/./b/../c") "/a/c";
      Run.eq ~show:Fun.id (n "/../../a") "/a";
      Run.eq ~show:Fun.id (n "/a/b/") "/a/b");
  Run.register "serve: source: an overlay overrides disk and close restores it" (fun () ->
      in_tmp (fun d ov ->
          let f = Filename.concat d "f.nl" and nw = Filename.concat d "new.nl" in
          write f "disk";
          ov f "ov";
          Run.eq ~show:Fun.id (Source.read (Filename.concat d "./f.nl")) "ov";
          Run.eq (Source.is_open f) true;
          Source.remove_overlay f;
          Run.eq (Source.is_open f) false;
          Run.eq ~show:Fun.id (Source.read f) "disk";
          Run.eq (Source.exists nw) false;
          ov nw "";
          Run.eq (Source.exists nw) true;
          Run.eq (Source.is_directory nw) false));
  Run.register "serve: source: readdir lists overlay files directly under the dir" (fun () ->
      in_tmp (fun d ov ->
          let sub = Filename.concat d "d" in
          Sys.mkdir sub 0o755;
          write (Filename.concat sub "a.nl") "";
          ov (Filename.concat sub "b.nl") "";
          ov (Filename.concat sub "e/c.nl") "";
          Run.eq ~show:(fun a -> sl (Array.to_list a)) (Source.readdir sub) [| "a.nl"; "b.nl" |]));
  Run.register "serve: source: tracing deduplicates in first-observation order" (fun () ->
      in_tmp (fun d _ ->
          let a = Filename.concat d "a" and b = Filename.concat d "b" and m = Filename.concat d "missing" in
          write a "AA";
          write b "BB";
          let (), tr =
            Source.tracing (fun () ->
                ignore (Source.read a);
                ignore (Source.exists b);
                ignore (Source.read a);
                try ignore (Source.read m) with Sys_error _ -> ())
          in
          let expect = [ (a, Source.File (sha "AA")); (b, Source.File (sha "BB")); (m, Source.Absent) ] in
          Run.eq ~show:(fun l -> sl (List.map fst l)) tr expect));
  Run.register "serve: source: tracing records the hash of the bytes read" (fun () ->
      in_tmp (fun d _ ->
          let a = Filename.concat d "a" in
          write a "payload";
          let s, tr = Source.tracing (fun () -> Source.read a) in
          Run.eq ~show:(fun l -> sl (List.map fst l)) tr [ (a, Source.File (sha s)) ]));
  Run.register "serve: source: tracing records a Dir observation" (fun () ->
      in_tmp (fun d _ ->
          write (Filename.concat d "x") "";
          write (Filename.concat d "y") "";
          let _, tr = Source.tracing (fun () -> Source.is_directory d) in
          Run.eq ~show:(fun l -> sl (List.map fst l)) tr [ (d, Source.Dir (sha "x\x00y")) ]));
  Run.register "serve: source: tracing propagates exceptions and restores state" (fun () ->
      in_tmp (fun d _ ->
          let a = Filename.concat d "a" in
          write a "A";
          (match Source.tracing (fun () -> ignore (Source.read a); failwith "boom") with
          | exception Failure _ -> ()
          | _ -> failwith "expected exception");
          let _, tr = Source.tracing (fun () -> ()) in
          Run.eq ~show:(fun l -> sl (List.map fst l)) tr [];
          ignore (Source.read a)));
  Run.register "serve: source: a read after exists records the bytes read; a later conflict poisons" (fun () ->
      in_tmp (fun d _ ->
          let p = Filename.concat d "p" in
          write p "one";
          State.uncacheable := false;
          let s, tr =
            Source.tracing (fun () ->
                ignore (Source.exists p);
                write p "two";
                let s = Source.read p in
                Run.eq (!State.uncacheable) false;
                write p "three";
                ignore (Source.exists p);
                s)
          in
          Run.eq ~show:Fun.id s "two";
          Run.eq ~show:(fun l -> sl (List.map (fun (p, o) -> p ^ (match o with Source.File h -> " file " ^ h | _ -> " other")) l))
            tr [ (p, Source.File (sha s)) ];
          Run.eq (!State.uncacheable) true;
          State.uncacheable := false));
  Run.register "serve: out: capture collects print_string, print_endline and printf" (fun () ->
      let r = Out.capture (fun () -> Out.print_string "a"; Out.print_endline "b"; Out.printf "%d\n" 3; 7) in
      Run.eq ~show:(fun (n, s) -> Printf.sprintf "(%d,%S)" n s) r (7, "ab\n3\n"));
  Run.register "serve: out: capture discards its buffer when f raises" (fun () ->
      (match Out.capture (fun () -> Out.print_string "lost"; failwith "boom") with
      | exception Failure _ -> ()
      | _ -> failwith "expected exception");
      Run.eq ~show:pr (Out.capture (fun () -> Out.print_string "x"; 1)) (1, "x"));
  Run.register "serve: out: run_child inside capture puts the child's stdout in the buffer" (fun () ->
      let r = Out.capture (fun () -> Out.run_child "/bin/sh" [| "sh"; "-c"; "echo hi; exit 3" |]) in
      Run.eq ~show:pr r (3, "hi\n"));
  Run.register "serve: out: run_child outside capture maps exit status" (fun () ->
      Run.eq ~show:string_of_int (Out.run_child "/bin/true" [| "true" |]) 0;
      Run.eq ~show:string_of_int (Out.run_child "/bin/false" [| "false" |]) 1);
  Run.register "serve: lint: no stdout write outside Out" (fun () ->
      let root = Run.repo_root () in
      let rec walk d =
        Sys.readdir (Filename.concat root d)
        |> Array.to_list |> List.sort compare
        |> List.concat_map (fun e ->
               let rel = d ^ "/" ^ e in
               if Sys.is_directory (Filename.concat root rel) then walk rel
               else if Filename.check_suffix e ".ml" then [ rel ]
               else [])
      in
      let files = List.filter (fun f -> f <> "nl/lib/io/out.ml") (walk "nl/lib" @ [ "nl/bin/main.ml" ]) in
      let rec delete sub s =
        let n = String.length sub and l = String.length s in
        let rec find i = if i + n > l then None else if String.sub s i n = sub then Some i else find (i + 1) in
        match find 0 with None -> s | Some i -> delete sub (String.sub s 0 i ^ String.sub s (i + n) (l - i - n))
      in
      let has sub s =
        let n = String.length sub and l = String.length s in
        let rec go i = i + n <= l && (String.sub s i n = sub || go (i + 1)) in
        go 0
      in
      (* [Format.pp_print_string] writes to a formatter, not stdout: Nl_rt.Pp (inlined text) uses it *)
      let allowed = [ "Out.print_string"; "Out.print_endline"; "Out.printf"; "Format.pp_print_string" ] in
      let banned = [ "print_string"; "print_endline"; "print_newline"; "Printf.printf"; "Format.printf"; "print_char"; "print_bytes"; "output_string stdout"; "Printf.fprintf stdout" ] in
      let bad =
        List.concat_map
          (fun f ->
            let lines = String.split_on_char '\n' (Run.read f) in
            List.concat
              (List.mapi
                 (fun i l ->
                   let l = List.fold_left (fun l a -> delete a l) l allowed in
                   if not (has "lint-allow: ambient-io" l) && List.exists (fun b -> has b l) banned then [ Printf.sprintf "%s:%d" f (i + 1) ] else [])
                 lines))
          files
      in
      if bad <> [] then failwith ("stdout write outside Out: " ^ String.concat ", " bad))
  ;
  let o = { (Driver.default_opts ()) with format = Json; deterministic = true; refine = false } in
  let a = fixture "state-a.nl" and b = fixture "state-b.nl" in
  Run.register "serve: state: a reset run reproduces the first" (fun () ->
      let run f =
        State.reset ();
        snd (Out.capture (fun () -> let ds, trust, contracts = Driver.check_files o [ f ] in Driver.print_diags ~trust ~contracts o ds ~elapsed_ms:0))
      in
      let x1 = run a in
      ignore (run b);
      let x2 = run a in
      Run.eq ~show:Fun.id x1 x2;
      let emit f = State.reset (); snd (Out.capture (fun () -> Tools.emit_file o ~out:None ~build:false ~name:None f)) in
      let e1 = emit a in
      ignore (emit b);
      let e2 = emit a in
      Run.eq ~show:Fun.id e1 e2);
  Run.register "serve: state: reset clears uncacheable" (fun () ->
      State.uncacheable := true;
      State.reset ();
      Run.eq !State.uncacheable false);
  Run.register "serve: state: a z3 error line marks the request uncacheable" (fun () ->
      with_solver (fun s ->
          State.reset ();
          (match Solver.check s ~script:"(assert (> undeclared 0))\n(check-sat)" () with
          | Solver.Unknown _ -> ()
          | _ -> failwith "expected Unknown");
          Run.eq !State.uncacheable true;
          State.reset ();
          (match Solver.check s ~script:"(declare-const x Int)(assert (and (> x 0) (< x 0)))(check-sat)" () with
          | Solver.Unsat -> ()
          | _ -> failwith "expected Unsat");
          Run.eq !State.uncacheable false));
  Run.register "serve: state: detected is the started solver's version" (fun () ->
      with_solver (fun s ->
          let d = Solver.detected () in
          Run.eq ~show:Fun.id d (Solver.version s);
          Run.eq ~show:Fun.id (Solver.detected ()) d));
  let jo = { (Driver.default_opts ()) with format = Json; deterministic = true } in
  let js = Yojson.Safe.to_string in
  let show_outcome = function Dispatch.Exit n -> Printf.sprintf "Exit %d" n | Usage l -> Printf.sprintf "Usage %S" l in
  Run.register "serve: dispatch: canonical fills defaults" (fun () ->
      let c opts files = Dispatch.canonical (Check { opts; apply = None; files }) in
      Run.eq ~show:js (c jo [ "a.nl" ]) (c { jo with strict = false } [ "a.nl" ]);
      Run.eq (c jo [ "a.nl" ] = c jo [ "./a.nl" ]) false);
  Run.register "serve: dispatch: cacheable, refine_affected, files_written" (fun () ->
      let open Dispatch in
      let test = Test { opts = jo; name = None; filter = None; cases = None; seed = None; timeout = None; keep = None; serve_dirs = []; serve_check = true; files = [ "x" ] } in
      let emit ?(module_ = false) out = Emit { opts = jo; out; build = false; name = None; module_; into = None; allow_runtime = false; file = "x" } in
      let fmt = Fmt { opts = jo; check = false; files = [ "x" ] } in
      let check ?(opts = jo) apply = Check { opts; apply; files = [ "x" ] } in
      let ty = Type { opts = jo; node = "0"; file = "x" } in
      List.iter
        (fun (what, r, c) -> Run.eq ~show:(fun b -> what ^ " " ^ string_of_bool b) (cacheable r) c)
        [ ("test", test, false); ("emit out", emit (Some "d"), false); ("emit", emit None, true);
          ("emit module", emit ~module_:true None, false); ("fmt", fmt, false);
          ("check apply", check (Some "machine-applicable"), false);
          ("check no-cache", check ~opts:{ jo with cache = false } None, false); ("check", check None, true) ];
      Run.eq ~show:sl (files_written fmt) [ "x" ];
      Run.eq ~show:sl (files_written (check None)) [];
      Run.eq (refine_affected ty) true;
      Run.eq (refine_affected (check ~opts:{ jo with refine = false } None)) false;
      Run.eq (refine_affected (check None)) true);
  Run.register "serve: dispatch: run gives Exit and Usage" (fun () ->
      Run.eq
        ~show:(fun (o, s) -> show_outcome o ^ " " ^ s)
        (Out.capture (fun () -> Dispatch.run (Vocab { format = Json; core = true; json = false })))
        (Dispatch.Exit 0, Vocab_core.text);
      Run.eq ~show:show_outcome
        (Dispatch.run (Check { opts = jo; apply = None; files = [ "missing.nl" ] }))
        (Usage "nl: missing.nl: no such file");
      Run.eq ~show:show_outcome
        (Dispatch.run (Audit { opts = jo; partial = true; parallel = false; refine = true; provenance = false; catch = false; sql = false; files = [ "x.nl" ] }))
        (Usage "nl audit: choose one audit: --partial, --refine, --parallel, --provenance, --catch or --sql"))

(* Rpc, Params, Serve.envelope *)
let init_proto () =
  let env s e = Serve.envelope ~stdout:s ~exit:e in
  Run.register "serve: envelope: the envelope cases" (fun () ->
      let eq a b = Run.eq ~show:Fun.id a b in
      eq (env "" 0) {|{"diagnostics":[],"results":[],"summary":null,"text":"","exit":0}|};
      eq (env "{\"summary\":{\"ok\":true}}\n" 0) {|{"diagnostics":[],"results":[],"summary":{"ok":true},"text":"","exit":0}|};
      let d = {|{"schema":1,"code":"x/y"}|} and r = {|{"module":"M","items":[]}|} in
      eq (env (d ^ "\n" ^ r ^ "\n{\"summary\":{\"ok\":false}}\n") 1)
        (Printf.sprintf {|{"diagnostics":[%s],"results":[%s],"summary":{"ok":false},"text":"","exit":1}|} d r);
      eq (env "{\"summary\":1}\n{\"summary\":2}\n" 0) {|{"diagnostics":[],"results":[{"summary":2}],"summary":1,"text":"","exit":0}|};
      eq (env "hello\n" 0) {|{"diagnostics":[],"results":[],"summary":null,"text":"hello\n","exit":0}|};
      eq (env "abc" 0) {|{"diagnostics":[],"results":[],"summary":null,"text":"abc","exit":0}|};
      eq (env "{\"a\": 1}\n" 0) {|{"diagnostics":[],"results":[],"summary":null,"text":"{\"a\": 1}\n","exit":0}|});
  Run.register "serve: rpc: every error row" (fun () ->
      let show = function
        | Ok (r : Rpc.request) -> "Ok " ^ r.meth
        | Error (id, (e : Rpc.error)) ->
            Printf.sprintf "Error (%s, %d)" (match id with Rpc.Null -> "null" | Int n -> string_of_int n | Str s -> s) e.code
      in
      let code s = match Rpc.decode s with Error (id, e) -> Error (id, { e with message = "" }) | Ok r -> Ok r in
      let err id c : (Rpc.request, Rpc.id * Rpc.error) result = Error (id, { code = c; message = ""; data = None }) in
      Run.eq ~show (code "{") (err Null Rpc.parse_error);
      Run.eq ~show (code "[]") (err Null Rpc.invalid_request);
      Run.eq ~show (code {|{"jsonrpc":"1.0","id":5,"method":"check"}|}) (err (Int 5) Rpc.invalid_request);
      Run.eq ~show (code {|{"jsonrpc":"2.0","id":5}|}) (err (Int 5) Rpc.invalid_request);
      Run.eq ~show (code {|{"jsonrpc":"2.0","id":1.5,"method":"x"}|}) (err Null Rpc.invalid_request);
      (match Rpc.decode {|{"jsonrpc":"2.0","method":"stats"}|} with
       | Ok { id = None; meth = "stats"; params = None } -> ()
       | _ -> failwith "notification");
      match Rpc.decode {|{"jsonrpc":"2.0","id":null,"method":"stats"}|} with
      | Ok { id = Some Null; _ } -> ()
      | _ -> failwith "null id");
  Run.register "serve: rpc: lines" (fun () ->
      Run.eq ~show:Fun.id (Rpc.result_line (Str "a") "null") {|{"jsonrpc":"2.0","id":"a","result":null}|};
      Run.eq ~show:Fun.id
        (Rpc.error_line Null { code = -32602; message = "m"; data = Some (`Assoc [ ("exit", `Int 2) ]) })
        {|{"jsonrpc":"2.0","id":null,"error":{"code":-32602,"message":"m","data":{"exit":2}}}|});
  Run.register "serve: params: decoding rules" (fun () ->
      let j s = Some (Yojson.Safe.from_string s) in
      let show = function Ok r -> Yojson.Safe.to_string (Dispatch.canonical r) | Error m -> "Error " ^ m in
      let o = { (Driver.default_opts ()) with format = Json; deterministic = true } in
      Run.eq ~show (Params.decode "check" (j {|{"files":["a.nl"]}|})) (Ok (Dispatch.Check { opts = o; apply = None; files = [ "a.nl" ] }));
      let err m = Error m in
      Run.eq ~show (Params.decode "check" (j {|{"files":"a.nl"}|})) (err "parameter files must be a non-empty array of strings");
      Run.eq ~show (Params.decode "check" (j {|{"files":["a"],"bogus":1}|})) (err "unknown parameter bogus for check");
      Run.eq ~show (Params.decode "expand" (j {|{}|})) (err "missing parameter file");
      Run.eq ~show (Params.decode "check" (j {|{"files":["a"],"format":"text"}|})) (err "parameter format must be \"json\"");
      Run.eq ~show (Params.decode "check" (j {|[]|})) (err "params must be an object");
      let rc = function Ok (Dispatch.Check { opts; _ }) | Ok (Test { opts; _ }) -> opts.runtime_checks | _ -> failwith "decode" in
      Run.eq (rc (Params.decode "test" (j {|{"files":["a"]}|}))) true;
      Run.eq (rc (Params.decode "check" (j {|{"files":["a"],"no_runtime_checks":true}|}))) false;
      Run.eq (rc (Params.decode "test" (j {|{"files":["a"],"no_runtime_checks":true}|}))) false;
      Run.eq ~show (Params.decode "check" (j {|{"files":["a"],"runtime_checks":true,"no_runtime_checks":true}|}))
        (err "runtime_checks and no_runtime_checks are exclusive");
      (match Params.decode "test" (j {|{"files":["a"],"timeout":2}|}) with
       | Ok (Test { timeout = Some 2.; _ }) -> ()
       | _ -> failwith "timeout");
      Run.eq ~show (Params.decode "check" (j {|{"files":["a"],"budget":null}|})) (Params.decode "check" (j {|{"files":["a"]}|}));
      (* the audit param catch decodes, and its memo key is not --partial's *)
      (match Params.decode "audit" (j {|{"files":["a"],"catch":true}|}) with
      | Ok (Dispatch.Audit { catch = true; partial = false; parallel = false; refine = false; provenance = false; files = [ "a" ]; _ }) -> ()
      | r -> failwith ("audit catch decode: " ^ show r));
      (match Params.decode "audit" (j {|{"files":["a"]}|}) with
      | Ok (Dispatch.Audit { catch = false; _ }) -> ()
      | r -> failwith ("audit decode: " ^ show r));
      (* a key audit does not take (here "see") is refused by the decoder as an unknown parameter *)
      (match Params.decode "audit" (j {|{"files":["a"],"see":true}|}) with
      | Error m -> Run.eq m "unknown parameter see for audit"
      | r -> failwith ("audit see: " ^ show r));
      let audit ~partial ~catch = Dispatch.canonical (Audit { opts = o; partial; parallel = false; refine = false; provenance = false; catch; sql = false; files = [ "a" ] }) in
      let field k j = match j with `Assoc l -> List.assoc_opt k l | _ -> None in
      Run.eq ~show:(fun o -> match o with Some j -> Yojson.Safe.to_string j | None -> "None") (field "catch" (audit ~partial:false ~catch:true)) (Some (`Bool true));
      Run.eq (audit ~partial:false ~catch:true = audit ~partial:true ~catch:false) false);
  Run.register "serve: params: the flag table matches the binary" (fun () ->
      let exe = Filename.concat (Run.repo_root ()) "nl/_build/default/bin/main.exe" in
      let re = Str.regexp "--\\([a-z][a-z-]*\\)" in
      let keys_of m =
        let tmp = Testlib.temp_file "nlhelp" ".txt" in
        let cmd = Printf.sprintf "%s %s --help=plain > %s 2>&1" (Filename.quote exe) m (Filename.quote tmp) in
        if Sys.command cmd <> 0 then failwith ("--help failed: " ^ m);
        let txt = In_channel.with_open_bin tmp In_channel.input_all in
        Sys.remove tmp;
        let rec go pos acc =
          match Str.search_forward re txt pos with
          | exception Not_found -> acc
          | _ -> go (Str.match_end ()) (Str.matched_group 1 txt :: acc)
        in
        go 0 []
        |> List.filter (fun k -> k <> "help" && k <> "version")
        |> List.map (fun k -> String.map (fun c -> if c = '-' then '_' else c) k)
        |> List.map (fun k -> if k = "no_runtime_checks" then "runtime_checks" else k)
        |> List.sort_uniq compare
      in
      let positional = [ ("check", "files"); ("fmt", "files"); ("test", "files"); ("audit", "files"); ("expand", "file");
                         ("emit", "file"); ("type", "file"); ("sig", "target"); ("build", "file"); ("scope", "files") ] in
      List.iter
        (fun m ->
          let rows = List.assoc m Params.table in
          let want = List.sort_uniq compare (List.map (fun (k, _, _) -> k) rows) in
          let have = List.sort_uniq compare (keys_of m @ Option.to_list (List.assoc_opt m positional)) in
          let have = List.map (fun k -> if k = "no_runtime_checks" then "runtime_checks" else k) have in
          Run.eq ~show:(fun l -> String.concat "," l) have want)
        [ "check"; "expand"; "emit"; "build"; "type"; "sig"; "examples"; "vocab"; "fmt"; "test"; "audit"; "scope" ]);
  Run.register "serve: params: build" (fun () ->
      let j s = Some (Yojson.Safe.from_string s) in
      (match Params.decode "build" (j {|{"file":"a.nl","serve_dir":"www","mount":"/app/","tracked":true}|}) with
      | Ok (Dispatch.Build { opts; target = None; file = Some "a.nl"; serve_dir = Some "www"; check = None; mount = Some "/app/"; tracked = true;
                             project = None; name = None; page = None; assets = None; native = false; out = None }) ->
          let req = Dispatch.Build { opts; target = None; file = Some "a.nl"; serve_dir = Some "www"; check = None; mount = Some "/app/"; tracked = true;
                                     project = None; name = None; page = None; assets = None; native = false; out = None } in
          assert (not (Dispatch.cacheable req));
          Run.eq ~show:Fun.id (Dispatch.method_name req) "build";
          (match Dispatch.canonical req with
          | `Assoc kv ->
              Run.eq ~show:(String.concat ",") (List.map fst kv)
                [ "method"; "opts"; "target"; "file"; "serve_dir"; "check"; "project"; "name"; "mount"; "page"; "assets"; "tracked"; "native"; "out" ]
          | _ -> failwith "canonical")
      | _ -> failwith "decode build");
      (match Params.decode "build" (j {|{"check":"www"}|}) with
      | Ok (Dispatch.Build { check = Some "www"; file = None; target = None; _ }) -> ()
      | _ -> failwith "decode check");
      (match Params.decode "build" (j {|{"check":"www","target":"ocaml"}|}) with
      | Ok (Dispatch.Build { target = Some Nl.Target.Ocaml; _ }) -> ()
      | _ -> failwith "decode target");
      assert (Result.is_error (Params.decode "build" (j {|{"check":"www","target":"js"}|}))));
  Run.register "serve: params: test serve_dir and no_serve_check" (fun () ->
      let j s = Some (Yojson.Safe.from_string s) in
      (match Params.decode "test" (j {|{"files":["a.nl"]}|}) with
      | Ok (Dispatch.Test { serve_dirs = []; serve_check = true; _ }) -> ()
      | _ -> failwith "defaults");
      (match Params.decode "test" (j {|{"files":["a.nl"],"serve_dir":["www","t"],"no_serve_check":true}|}) with
      | Ok (Dispatch.Test { serve_dirs = [ "www"; "t" ]; serve_check = false; _ } as req) -> (
          match Dispatch.canonical req with
          | `Assoc kv ->
              assert (List.assoc "serve_dirs" kv = `List [ `String "www"; `String "t" ]);
              assert (List.assoc "serve_check" kv = `Bool false)
          | _ -> failwith "canonical")
      | _ -> failwith "decode");
      assert (Result.is_error (Params.decode "test" (j {|{"files":["a.nl"],"serve_dir":"www"}|})));
      assert (Result.is_error (Params.decode "test" (j {|{"files":["a.nl"],"serve_dir":[1]}|}))));
  Run.register "serve: handle: shutdown stops and a notification is silent" (fun () ->
      let st = Serve.create ~cache:false () in
      let show (r, k) = Printf.sprintf "(%s, %s)" (Option.fold ~none:"None" ~some:(Printf.sprintf "Some %S") r)
                          (match k with `Continue -> "Continue" | `Stop -> "Stop") in
      Run.eq ~show (Serve.handle st {|{"jsonrpc":"2.0","method":"close","params":{"file":"x.nl"}}|}) (None, `Continue);
      Run.eq ~show (Serve.handle st "  ") (None, `Continue);
      Run.eq ~show (Serve.handle st {|{"jsonrpc":"2.0","id":1,"method":"shutdown"}|})
        (Some "{\"jsonrpc\":\"2.0\",\"id\":1,\"result\":null}", `Stop))

(* the result cache through in-process [Serve.handle]. Requests name files by
   absolute path into a fresh copy of the fixtures, each test with a fresh XDG_CACHE_HOME. *)
let with_env name value f =
  let old = Sys.getenv_opt name in
  Unix.putenv name value;
  Fun.protect f ~finally:(fun () -> Unix.putenv name (Option.value old ~default:""))

let init_memo () =
  let js = Yojson.Safe.to_string in
  let call st meth (params : Yojson.Safe.t) =
    match Serve.handle st (js (`Assoc [ ("jsonrpc", `String "2.0"); ("id", `Int 1); ("method", `String meth); ("params", params) ])) with
    | Some r, _ -> r
    | None, _ -> failwith "no response"
  in
  let check ?(extra = []) st f = call st "check" (`Assoc ((("files", `List [ `String f ]) :: extra))) in
  let stats st =
    match Yojson.Safe.from_string (call st "stats" (`Assoc [])) with
    | `Assoc l -> js (List.assoc "result" l)
    | _ -> failwith "stats"
  in
  let st_is ~h ~d ~m ~u ~e st =
    Run.eq ~show:Fun.id (stats st)
      (Printf.sprintf {|{"hits":%d,"disk_hits":%d,"misses":%d,"uncached":%d,"entries":%d}|} h d m u e)
  in
  let fixtures f =
    in_tmp (fun d _ ->
        List.iter
          (fun n -> write (Filename.concat d n) (In_channel.with_open_bin (fixture n) In_channel.input_all))
          [ "a.nl"; "imp.nl"; "sig.nli"; "timeout.nl" ];
        with_env "XDG_CACHE_HOME" (Filename.concat d "xdg") (fun () -> f d (Filename.concat d)))
  in
  let store_files d =
    let s = Filename.concat d "xdg/nl/serve" in
    if Sys.file_exists s then
      List.filter (fun n -> Filename.check_suffix n ".json") (Array.to_list (Sys.readdir s)) |> List.map (Filename.concat s)
    else []
  in
  let differ a b = if a = b then failwith ("expected different results, both:\n" ^ a) in
  Run.register "serve: memo: a repeated check is a hit with identical bytes" (fun () ->
      fixtures (fun _ p ->
          let st = Serve.create ~cache:true () in
          let r1 = check st (p "a.nl") in
          let r2 = check st (p "a.nl") in
          Run.eq ~show:Fun.id r2 r1;
          st_is ~h:1 ~d:0 ~m:1 ~u:0 ~e:1 st));
  Run.register "serve: memo: scope, a hit, then a changed base file is a miss" (fun () ->
      fixtures (fun _ p ->
          let st = Serve.create ~cache:true () in
          let scope extra = call st "scope" (`Assoc (("files", `List [ `String (p "a.nl") ]) :: extra)) in
          let result r = match Yojson.Safe.from_string r with `Assoc l -> (match List.assoc "result" l with `Assoc e -> e | _ -> []) | _ -> [] in
          (* the snapshot lands in results, summary null on success *)
          let r0 = result (scope []) in
          Run.eq ~show:js (List.assoc "summary" r0) `Null;
          Run.eq ~show:js (List.assoc "exit" r0) (`Int 0);
          let snap = match List.assoc "results" r0 with `List [ s ] -> js s | _ -> failwith "results" in
          Run.contains snap {|{"scope":1,"files":[|};
          write (p "base.json") snap;
          let b = [ ("base", `String (p "base.json")) ] in
          let r1 = scope b in
          let r2 = scope b in
          Run.eq ~show:Fun.id r2 r1;
          Run.contains r1 {|"results":[{"scope_delta":1,|};
          (* the base is read through Source: a changed base file is a miss with a new delta *)
          write (p "base.json") (Str.global_replace (Str.regexp_string {|"test":0|}) {|"test":1|} snap);
          let r3 = scope b in
          differ r1 r3;
          Run.contains r3 {|"tests":{"test":{"before":1,"after":0}}|};
          st_is ~h:1 ~d:0 ~m:3 ~u:0 ~e:2 st));
  Run.register "serve: memo: a fresh state serves check from disk" (fun () ->
      fixtures (fun _ p ->
          let r1 = check (Serve.create ~cache:true ()) (p "a.nl") in
          let st = Serve.create ~cache:true () in
          Run.eq ~show:Fun.id (check st (p "a.nl")) r1;
          st_is ~h:0 ~d:1 ~m:0 ~u:0 ~e:1 st));
  Run.register "serve: memo: --no-cache and no_cache bypass both layers" (fun () ->
      fixtures (fun d p ->
          let st = Serve.create ~cache:false () in
          ignore (check st (p "a.nl"));
          ignore (check st (p "a.nl"));
          st_is ~h:0 ~d:0 ~m:0 ~u:2 ~e:0 st;
          Run.eq ~show:sl (store_files d) [];
          let st = Serve.create ~cache:true () in
          ignore (check ~extra:[ ("no_cache", `Bool true) ] st (p "a.nl"));
          st_is ~h:0 ~d:0 ~m:0 ~u:1 ~e:0 st;
          Run.eq ~show:sl (store_files d) []));
  Run.register "serve: memo: an .nli change invalidates the importer" (fun () ->
      fixtures (fun _ p ->
          let st = Serve.create ~cache:true () in
          let r1 = check st (p "imp.nl") in
          write (p "sig.nli") "(val getenv? : (-> string string) (shim \"Sys.getenv\") (effect ambient))\n";
          let r2 = check st (p "imp.nl") in
          differ r1 r2;
          Run.contains r2 "found string";
          let ov = `Assoc [ ("file", `String (p "sig.nli")); ("text", `String "(val getenv? : (-> string int) (shim \"Sys.getenv\") (effect ambient))\n") ] in
          ignore (call st "open" ov);
          Fun.protect ~finally:(fun () -> Source.remove_overlay (p "sig.nli")) (fun () ->
              let r3 = check st (p "imp.nl") in
              Run.contains r3 "found int";
              ignore (call st "close" (`Assoc [ ("file", `String (p "sig.nli")) ])));
          Sys.remove (p "sig.nli");
          let r4 = check st (p "imp.nl") in
          Run.contains r4 "cannot read sig.nli";
          st_is ~h:0 ~d:0 ~m:4 ~u:0 ~e:1 st));
  Run.register "serve: memo: a refine/timeout result is not stored" (fun () ->
      if not (z3_available ()) then Out.print_endline "  (skipped: z3 not on PATH)"
      else
        fixtures (fun _ p ->
            let st = Serve.create ~cache:true () in
            let r1 = check st (p "timeout.nl") in
            let r2 = check st (p "timeout.nl") in
            Run.contains r1 "refine/timeout";
            Run.contains r2 "refine/timeout";
            st_is ~h:0 ~d:0 ~m:2 ~u:0 ~e:0 st));
  Run.register "serve: memo: an uncacheable verdict is not stored" (fun () ->
      fixtures (fun d p ->
          (* the key's z3 component is probed once per process: probe it with the real PATH *)
          ignore (Solver.detected ());
          let bin = Filename.concat d "bin" in
          Sys.mkdir bin 0o755;
          write (Filename.concat bin "z3") "#!/bin/sh\necho junk\n";
          Unix.chmod (Filename.concat bin "z3") 0o755;
          with_env "PATH" (bin ^ ":" ^ Option.value (Sys.getenv_opt "PATH") ~default:"") (fun () ->
              let st = Serve.create ~cache:true () in
              let r1 = check st (p "a.nl") in
              let r2 = check st (p "a.nl") in
              Run.eq ~show:Fun.id r2 r1;
              st_is ~h:0 ~d:0 ~m:2 ~u:0 ~e:0 st;
              Run.eq ~show:sl (store_files d) [])));
  Run.register "serve: memo: eviction" (fun () ->
      fixtures (fun d _ ->
          let s = Filename.concat d "xdg/nl/serve" in
          ignore (Sys.command ("mkdir -p " ^ Filename.quote s));
          for i = 0 to 4096 do
            let f = Filename.concat s (Printf.sprintf "%05d.json" i) in
            write f "{}";
            let t = 1_000_000. +. float_of_int i in
            Unix.utimes f t t
          done;
          ignore (Memo.create ~enabled:true ());
          let left = List.sort compare (List.map Filename.basename (store_files d)) in
          Run.eq ~show:string_of_int (List.length left) 3072;
          Run.eq ~show:Fun.id (List.hd left) "01025.json"));
  Run.register "serve: memo: a corrupt store entry is a miss and is replaced" (fun () ->
      fixtures (fun d p ->
          let r1 = check (Serve.create ~cache:true ()) (p "a.nl") in
          let f = match store_files d with [ f ] -> f | l -> failwith ("store files: " ^ sl l) in
          write f {|{"schema":1,"tra|};
          let st = Serve.create ~cache:true () in
          Run.eq ~show:Fun.id (check st (p "a.nl")) r1;
          st_is ~h:0 ~d:0 ~m:1 ~u:0 ~e:1 st;
          ignore (Yojson.Safe.from_file f)));
  Run.register "serve: memo: an on-disk edit of the checked file is a miss" (fun () ->
      fixtures (fun _ p ->
          let st = Serve.create ~cache:true () in
          let text = In_channel.with_open_bin (p "a.nl") In_channel.input_all in
          let r1 = check st (p "a.nl") in
          write (p "a.nl") "(fn find ((n : int)) : (option int)\n  n)\n";
          let r2 = check st (p "a.nl") in
          Run.contains r2 "type/mismatch";
          write (p "a.nl") text;
          Run.eq ~show:Fun.id (check st (p "a.nl")) r1;
          st_is ~h:0 ~d:0 ~m:3 ~u:0 ~e:1 st));
  (* the trace holds the path the kernel resolved, so a symlink before a [..] is honoured *)
  let bad = "(fn find ((n : int)) : (option int)\n  n)\n" in
  let symlinked d =
    let proj = Filename.concat d "proj" and elsewhere = Filename.concat d "elsewhere" in
    Sys.mkdir proj 0o755;
    Sys.mkdir elsewhere 0o755;
    Sys.mkdir (Filename.concat elsewhere "real") 0o755;
    Unix.symlink "../elsewhere/real" (Filename.concat proj "sub");
    (proj, elsewhere)
  in
  Run.register "serve: memo: a symlink before .. in the checked path is honoured" (fun () ->
      fixtures (fun d p ->
          let proj, elsewhere = symlinked d in
          let good = In_channel.with_open_bin (p "a.nl") In_channel.input_all in
          write (Filename.concat proj "a.nl") good;
          write (Filename.concat elsewhere "a.nl") good;
          let f = Filename.concat proj "sub/../a.nl" in
          let st = Serve.create ~cache:true () in
          let r1 = check st f in
          Run.contains r1 {|"ok":true|};
          write (Filename.concat elsewhere "a.nl") bad;
          let r2 = check (Serve.create ~cache:true ()) f in
          Run.contains r2 "type/mismatch";
          let r3 = check st f in
          Run.contains r3 "type/mismatch";
          (* st's memo entry is stale and dropped; the fresh state's new disk entry is valid *)
          st_is ~h:0 ~d:1 ~m:1 ~u:0 ~e:1 st));
  Run.register "serve: memo: an import of ../x.nli from a symlinked dir is honoured" (fun () ->
      fixtures (fun d p ->
          let proj, elsewhere = symlinked d in
          let sig_ = In_channel.with_open_bin (p "sig.nli") In_channel.input_all in
          let imp = In_channel.with_open_bin (p "imp.nl") In_channel.input_all in
          let imp = Str.global_replace (Str.regexp_string {|"sig.nli"|}) {|"../sig.nli"|} imp in
          write (Filename.concat elsewhere "real/imp.nl") imp;
          write (Filename.concat elsewhere "sig.nli") sig_;
          write (Filename.concat proj "sig.nli") sig_;
          let f = Filename.concat proj "sub/imp.nl" in
          let st = Serve.create ~cache:true () in
          let r1 = check st f in
          Run.contains r1 {|"ok":true|};
          write (Filename.concat elsewhere "sig.nli")
            "(val getenv? : (-> string string) (shim \"Sys.getenv\") (effect ambient))\n";
          let r2 = check (Serve.create ~cache:true ()) f in
          Run.contains r2 "found string";
          let r3 = check st f in
          Run.contains r3 "found string";
          (* st's memo entry is stale and dropped; the fresh state's new disk entry is valid *)
          st_is ~h:0 ~d:1 ~m:1 ~u:0 ~e:1 st))
;
  (* the limits, on fabricated keys: [Memo.store]/[Memo.lookup] directly, no run *)
  let vocab = Dispatch.Vocab { format = Json; core = false; json = false } in
  let chk = Dispatch.Check { opts = Driver.default_opts (); apply = None; files = [ "x.nl" ] } in
  let ok = {|{"diagnostics":[]}|} in
  let entries m = match Memo.stats m with `Assoc l -> List.assoc "entries" l | _ -> `Null in
  let k i = Printf.sprintf "key%05d" i in
  let show_opt = Option.fold ~none:"None" ~some:(Printf.sprintf "Some %S") in
  Run.register "serve: memo: fifo bound" (fun () ->
      fixtures (fun _ _ ->
          State.uncacheable := false;
          let m = Memo.create ~enabled:true () in
          for i = 0 to 1024 do Memo.store m vocab (k i) ~trace:[] ~exit:0 ok done;
          Run.eq ~show:show_opt (Memo.lookup m vocab (k 0)) None;
          Run.eq ~show:show_opt (Memo.lookup m vocab (k 1)) (Some ok);
          Run.eq ~show:js (entries m) (`Int 1024)));
  Run.register "serve: memo: compaction" (fun () ->
      fixtures (fun _ _ ->
          State.uncacheable := false;
          let m = Memo.create ~enabled:true () in
          for i = 0 to 9 do Memo.store m vocab (k i) ~trace:[] ~exit:0 ok done;
          for _ = 1 to 3000 do Memo.store m vocab (k 3) ~trace:[] ~exit:0 ok done;
          Run.eq ~show:js (entries m) (`Int 10);
          Run.eq ~show:show_opt (Memo.lookup m vocab (k 3)) (Some ok);
          Run.eq ~show:show_opt (Memo.lookup m vocab (k 0)) (Some ok);
          (* the compacted queue still evicts oldest first: fill to the bound, then one more *)
          for i = 100 to 1114 do Memo.store m vocab (k i) ~trace:[] ~exit:0 ok done;
          Run.eq ~show:js (entries m) (`Int 1024);
          Run.eq ~show:show_opt (Memo.lookup m vocab (k 0)) None;
          Run.eq ~show:show_opt (Memo.lookup m vocab (k 1)) (Some ok);
          Run.eq ~show:show_opt (Memo.lookup m vocab (k 3)) (Some ok)));
  Run.register "serve: memo: eviction cadence" (fun () ->
      fixtures (fun d _ ->
          State.uncacheable := false;
          let s = Filename.concat d "xdg/nl/serve" in
          ignore (Sys.command ("mkdir -p " ^ Filename.quote s));
          for i = 0 to 4095 do
            let f = Filename.concat s (Printf.sprintf "dummy%05d.json" i) in
            write f "{}";
            let t = 1_000_000. +. float_of_int i in
            Unix.utimes f t t
          done;
          let m = Memo.create ~enabled:true () in
          Run.eq ~show:string_of_int (List.length (store_files d)) 4096;
          for i = 0 to 255 do Memo.store m chk (k i) ~trace:[] ~exit:0 ok done;
          let left = List.map Filename.basename (store_files d) in
          Run.eq ~show:string_of_int (List.length left) 3072;
          Run.eq ~show:string_of_int (List.length (List.filter (fun n -> String.starts_with ~prefix:"key" n) left)) 256));
  Run.register "serve: memo: an audit --refine timeout is not stored" (fun () ->
      fixtures (fun _ _ ->
          State.uncacheable := false;
          let m = Memo.create ~enabled:true () in
          let r = {|{"diagnostics":[],"results":[{"audit":"refine","kind":"timeout","fn":"f"}],"summary":null,"text":"","exit":0}|} in
          Memo.store m vocab (k 0) ~trace:[] ~exit:0 r;
          Run.eq ~show:js (entries m) (`Int 0);
          let r' = {|{"diagnostics":[],"results":[{"audit":"refine","kind":"proved","fn":"f"}],"summary":null,"text":"","exit":0}|} in
          Memo.store m vocab (k 1) ~trace:[] ~exit:0 r';
          Run.eq ~show:js (entries m) (`Int 1)));
  Run.register "serve: memo: eviction removes old .part orphans" (fun () ->
      fixtures (fun d _ ->
          let s = Filename.concat d "xdg/nl/serve" in
          ignore (Sys.command ("mkdir -p " ^ Filename.quote s));
          let old = Filename.concat s "tmpold.part" and fresh = Filename.concat s "tmpnew.part" in
          write old "x";
          write fresh "x";
          let t = Unix.time () -. 7200. in
          Unix.utimes old t t;
          ignore (Memo.create ~enabled:true ());
          Run.eq (Sys.file_exists old) false;
          Run.eq (Sys.file_exists fresh) true))

(* the identity sweep and the memo-hit timing. *)
let init_identity () =
  let read_all ic = In_channel.input_all ic in
  let nl_files dir =
    Sys.readdir dir |> Array.to_list |> List.filter (fun n -> Filename.check_suffix n ".nl") |> List.sort compare
    |> List.map (Filename.concat dir)
  in
  let first n s = if String.length s <= n then s else String.sub s 0 n ^ "..." in
  Run.register "serve: identity: every example file, one serve process" (fun () ->
      let root = Run.repo_root () in
      let exe = Filename.concat root "nl/_build/default/bin/main.exe" in
      let old_cwd = Sys.getcwd () in
      Sys.chdir root;
      Fun.protect ~finally:(fun () -> Sys.chdir old_cwd) (fun () ->
          let examples = nl_files "examples" in
          let s x = `String x and f1 f = `List [ `String f ] in
          (* (method, params, CLI argv after the command name) *)
          let per_file f =
            [ ("check", [ ("files", f1 f) ], [ f ]);
              ("expand", [ ("file", s f) ], [ f ]);
              ("emit", [ ("file", s f); ("no_refine", `Bool true) ], [ "--no-refine"; f ]);
              ("sig", [ ("target", s f) ], [ f ]);
              ("fmt", [ ("files", f1 f); ("check", `Bool true) ], [ "--check"; f ]) ]
          in
          (* the first top form headed [fn], at its last child *)
          let fn_body f =
            let src = In_channel.with_open_bin f In_channel.input_all in
            let r = Reader.read_string ~file:f src in
            List.find_mapi
              (fun i (t : Sexp.top) ->
                match t.form.node with
                | List (_, ({ node = Atom (Ident, "fn"); _ } :: _ as l)) -> Some (Printf.sprintf "%d,%d" i (List.length l - 1))
                | _ -> None)
              r.tops
          in
          let per_example f =
            (match fn_body f with Some p -> [ ("type", [ ("file", s f); ("node", s p) ], [ "--node"; p; f ]) ] | None -> [])
            @ List.map (fun k -> ("audit", [ ("files", f1 f); (k, `Bool true) ], [ "--" ^ k; f ])) [ "partial"; "parallel"; "refine" ]
            @ [ ("scope", [ ("files", f1 f) ], [ f ]) ]
          in
          let reqs =
            List.concat_map per_file examples
            @ List.concat_map per_example examples
            @ [ ("vocab", [], []); ("vocab", [ ("core", `Bool true) ], [ "--core" ]); ("examples", [ ("root", s ".") ], [ "--root"; "." ]);
                ("check", [ ("files", f1 "examples/missing.nl") ], [ "examples/missing.nl" ]);
                ("expand", [ ("file", s (List.hd examples)); ("node", s "999") ], [ "--node"; "999"; List.hd examples ]) ]
          in
          (* the serve child: protocol on pipes, its stderr discarded *)
          let in_r, in_w = Unix.pipe ~cloexec:true () and out_r, out_w = Unix.pipe ~cloexec:true () in
          let null = Unix.openfile "/dev/null" [ Unix.O_WRONLY; Unix.O_CLOEXEC ] 0 in
          let pid = Unix.create_process exe [| exe; "serve"; "--no-cache" |] in_r out_w null in
          List.iter Unix.close [ in_r; out_w; null ];
          let to_srv = Unix.out_channel_of_descr in_w and from_srv = Unix.in_channel_of_descr out_r in
          let ask id meth params =
            let line =
              Yojson.Safe.to_string
                (`Assoc [ ("jsonrpc", `String "2.0"); ("id", `Int id); ("method", `String meth); ("params", `Assoc params) ])
            in
            output_string to_srv (line ^ "\n");
            flush to_srv;
            match In_channel.input_line from_srv with Some r -> r | None -> failwith "serve closed its output"
          in
          let cli meth args =
            let fmt = if meth = "vocab" then [ "--format"; "json" ] else [ "--format"; "json"; "--deterministic" ] in
            let argv = Array.of_list ((exe :: meth :: fmt) @ args) in
            let ((o, _, e) as p) = Unix.open_process_args_full exe argv (Unix.environment ()) in
            let stdout = read_all o in
            let stderr = read_all e in
            let code = match Unix.close_process_full p with Unix.WEXITED n -> n | _ -> -1 in
            (stdout, stderr, code)
          in
          let mismatches = ref [] and usage = ref 0 and type_ok = ref 0 in
          let t0 = Unix.gettimeofday () in
          let n = List.length reqs in
          let st = ref (Unix.WEXITED 255) and shut = ref "" in
          Fun.protect
            ~finally:(fun () ->
              close_out_noerr to_srv;
              close_in_noerr from_srv;
              try ignore (Unix.waitpid [] pid) with Unix.Unix_error _ -> ())
            (fun () ->
          List.iteri
            (fun i (meth, params, args) ->
              let id = i + 1 in
              let resp = ask id meth params in
              let stdout, stderr, code = cli meth args in
              let prefix = Printf.sprintf {|{"jsonrpc":"2.0","id":%d,"result":|} id in
              let expected, got =
                if code = 2 && stdout = "" then (
                  incr usage;
                  let line = if String.ends_with ~suffix:"\n" stderr then String.sub stderr 0 (String.length stderr - 1) else stderr in
                  let msg =
                    if String.starts_with ~prefix:"nl: " line then String.sub line 4 (String.length line - 4) else line
                  in
                  let got =
                    match Yojson.Safe.from_string resp with
                    | `Assoc l -> (
                        match List.assoc_opt "error" l with
                        | Some (`Assoc e) -> (
                            match (List.assoc_opt "code" e, List.assoc_opt "message" e) with
                            | Some (`Int c), Some (`String m) ->
                                Printf.sprintf "error %d %s data %s" c m
                                  (match List.assoc_opt "data" e with Some d -> Yojson.Safe.to_string d | None -> "none")
                            | _ -> resp)
                        | _ -> resp)
                    | _ -> resp
                    | exception _ -> resp
                  in
                  (Printf.sprintf "error %d %s data %s" Rpc.invalid_params msg {|{"exit":2}|}, got))
                else
                  let got =
                    if String.starts_with ~prefix resp && String.ends_with ~suffix:"}" resp then
                      String.sub resp (String.length prefix) (String.length resp - String.length prefix - 1)
                    else resp
                  in
                  if meth = "type" && code = 0 then incr type_ok;
                  (Serve.envelope ~stdout ~exit:code, got)
              in
              if expected <> got then
                mismatches :=
                  Printf.sprintf "%s %s (%s)\n  cli:   %s\n  serve: %s" meth
                    (Yojson.Safe.to_string (`Assoc params)) (String.concat " " args) (first 400 expected) (first 400 got)
                  :: !mismatches)
            reqs;
          shut := ask (n + 1) "shutdown" [];
          close_out to_srv;
          close_in from_srv;
          st := snd (Unix.waitpid [] pid));
          let shut = !shut and st = !st in
          Out.printf "  (sweep: %d requests, %.1f s)\n" n (Unix.gettimeofday () -. t0);
          (match List.rev !mismatches with
          | [] -> ()
          | l -> failwith (Printf.sprintf "%d mismatches:\n%s" (List.length l) (String.concat "\n" l)));
          Run.eq ~show:string_of_int !usage 2;
          Run.eq (!type_ok >= 1) true;
          Run.eq (n > 400) true;
          Run.eq ~show:Fun.id shut (Printf.sprintf {|{"jsonrpc":"2.0","id":%d,"result":null}|} (n + 1));
          Run.eq (st = Unix.WEXITED 0) true));
  Run.register "serve: identity: cache-on examples pass" (fun () ->
      let root = Run.repo_root () in
      let exe = Filename.concat root "nl/_build/default/bin/main.exe" in
      let old_cwd = Sys.getcwd () in
      Sys.chdir root;
      Fun.protect ~finally:(fun () -> Sys.chdir old_cwd) (fun () ->
          let examples = nl_files "examples" in
          let env =
            Array.append
              (Array.of_list
                 (List.filter (fun e -> not (String.starts_with ~prefix:"XDG_CACHE_HOME=" e)) (Array.to_list (Unix.environment ()))))
              [| "XDG_CACHE_HOME=" ^ tmp_dir () |]
          in
          let in_r, in_w = Unix.pipe ~cloexec:true () and out_r, out_w = Unix.pipe ~cloexec:true () in
          let null = Unix.openfile "/dev/null" [ Unix.O_WRONLY; Unix.O_CLOEXEC ] 0 in
          let pid = Unix.create_process_env exe [| exe; "serve" |] env in_r out_w null in
          List.iter Unix.close [ in_r; out_w; null ];
          let to_srv = Unix.out_channel_of_descr in_w and from_srv = Unix.in_channel_of_descr out_r in
          let next = ref 0 in
          (* the raw bytes of the result member of the response *)
          let ask meth params =
            incr next;
            let line =
              Yojson.Safe.to_string
                (`Assoc [ ("jsonrpc", `String "2.0"); ("id", `Int !next); ("method", `String meth); ("params", `Assoc params) ])
            in
            output_string to_srv (line ^ "\n");
            flush to_srv;
            let resp = match In_channel.input_line from_srv with Some r -> r | None -> failwith "serve closed its output" in
            let prefix = Printf.sprintf {|{"jsonrpc":"2.0","id":%d,"result":|} !next in
            if String.starts_with ~prefix resp && String.ends_with ~suffix:"}" resp then
              String.sub resp (String.length prefix) (String.length resp - String.length prefix - 1)
            else resp
          in
          let cli f =
            let argv = [| exe; "check"; "--format"; "json"; "--deterministic"; f |] in
            let ((o, _, e) as p) = Unix.open_process_args_full exe argv (Unix.environment ()) in
            let stdout = read_all o in
            ignore (read_all e);
            let code = match Unix.close_process_full p with Unix.WEXITED n -> n | _ -> -1 in
            Serve.envelope ~stdout ~exit:code
          in
          let mismatches = ref [] and stats = ref "" and st = ref (Unix.WEXITED 255) in
          let t0 = Unix.gettimeofday () in
          Fun.protect
            ~finally:(fun () ->
              close_out_noerr to_srv;
              close_in_noerr from_srv;
              try ignore (Unix.waitpid [] pid) with Unix.Unix_error _ -> ())
            (fun () ->
              List.iter
                (fun f ->
                  let ps = [ ("files", `List [ `String f ]) ] in
                  let r1 = ask "check" ps in
                  let r2 = ask "check" ps in
                  let expected = cli f in
                  if r1 <> expected || r2 <> expected then
                    mismatches :=
                      Printf.sprintf "%s\n  cli:    %s\n  first:  %s\n  second: %s" f (first 300 expected) (first 300 r1)
                        (first 300 r2)
                      :: !mismatches)
                examples;
              stats := ask "stats" [];
              ignore (ask "shutdown" []);
              close_out to_srv;
              close_in from_srv;
              st := snd (Unix.waitpid [] pid));
          Out.printf "  (cache-on: %d files, %.1f s)\n" (List.length examples) (Unix.gettimeofday () -. t0);
          (match List.rev !mismatches with
          | [] -> ()
          | l -> failwith (Printf.sprintf "%d mismatches:\n%s" (List.length l) (String.concat "\n" l)));
          Run.eq (List.length examples > 10) true;
          (match Yojson.Safe.from_string !stats with
          | `Assoc l -> Run.eq ~show:Yojson.Safe.to_string (List.assoc "hits" l) (`Int (List.length examples))
          | _ -> failwith ("stats: " ^ !stats));
          Run.eq (!st = Unix.WEXITED 0) true));
  Run.register "serve: perf: a memo hit of the largest example is under 50 ms" (fun () ->
      let dir = Filename.concat (Run.repo_root ()) "examples" in
      let size f = (Unix.stat f).st_size in
      let f =
        List.fold_left (fun best f -> if size f > size best then f else best) (List.hd (nl_files dir)) (nl_files dir)
      in
      with_env "XDG_CACHE_HOME" (tmp_dir ()) (fun () ->
          let st = Serve.create ~cache:true () in
          let js = Yojson.Safe.to_string in
          let req meth params = js (`Assoc [ ("jsonrpc", `String "2.0"); ("id", `Int 1); ("method", `String meth); ("params", `Assoc params) ]) in
          let text = In_channel.with_open_bin f In_channel.input_all in
          ignore (Serve.handle st (req "open" [ ("file", `String f); ("text", `String text) ]));
          Fun.protect ~finally:(fun () -> Source.remove_overlay f) (fun () ->
              let check = req "check" [ ("files", `List [ `String f ]) ] in
              let r0 = Serve.handle st check in
              let times =
                List.init 5 (fun _ ->
                    let t = Unix.gettimeofday () in
                    let r = Serve.handle st check in
                    let dt = Unix.gettimeofday () -. t in
                    Run.eq (r = r0) true;
                    dt)
              in
              (match Serve.handle st (req "stats" []) with
              | Some r, _ -> Run.contains r {|"hits":5,"disk_hits":0,"misses":1|}
              | None, _ -> failwith "no stats");
              let median = List.nth (List.sort compare times) 2 in
              Out.printf "  (perf: %s, %d bytes, median %.6f s)\n" (Filename.basename f) (size f) median;
              if median >= 0.050 then failwith (Printf.sprintf "median %.4f s >= 0.050 s" median))))

let init_memo () = init_memo (); init_identity ()
