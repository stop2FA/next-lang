(* the prelude's (example ..) items run. One synthetic .nl per prelude module holds its native examples
   verbatim, each at the line and column it has in the .nli (so a test named [example Pex_list:L:C] points at
   list.nli:L:C), and [main.exe test --seed 1] runs them all in one project; the examples of (target
   melange)-only items go to one more file, which [main.exe check --target melange] type-checks (melange
   drops tests, so they never run). *)

let exe () = Filename.concat (Run.repo_root ()) "nl/_build/default/bin/main.exe"

let child_keys = [ "PATH"; "HOME"; "OPAMSWITCH"; "OPAM_SWITCH_PREFIX"; "OCAMLPATH"; "CAML_LD_LIBRARY_PATH"; "TMPDIR" ]

let child_env () =
  Array.of_list (List.filter_map (fun k -> Option.map (fun v -> k ^ "=" ^ v) (Sys.getenv_opt k)) child_keys)

let run argv =
  let exe = exe () in
  let ((o, _, e) as p) = Unix.open_process_args_full exe (Array.of_list (exe :: argv)) (child_env ()) in
  let out = In_channel.input_all o and err = In_channel.input_all e in
  let code = match Unix.close_process_full p with Unix.WEXITED n -> n | _ -> -1 in
  (code, out ^ err)

(* every prelude module with its examples, in Nli.prelude_files order *)
let examples () =
  List.map
    (fun (mname, src) ->
      let file = (if mname = "" then "stdlib" else String.uncapitalize_ascii mname) ^ ".nli" in
      match Nl.Nli.parse_with_examples ~prelude:true ~file src with
      | Ok (_, exs) -> (file, exs)
      | Error ds -> failwith (file ^ ": " ^ String.concat "; " (List.map (fun (d : Nl.Diag.t) -> d.message) ds)))
    Nl.Nli.prelude_files

(* the examples' texts, each placed at its own line and column *)
let placed (exs : Nl.Nli.example list) =
  let b = Buffer.create 256 and line = ref 1 in
  List.iter
    (fun (x : Nl.Nli.example) ->
      if x.espan.start.line < !line then Buffer.add_char b '\n'
      else
        while !line < x.espan.start.line do
          Buffer.add_char b '\n';
          incr line
        done;
      Buffer.add_string b (String.make (x.espan.start.col - 1) ' ');
      Buffer.add_string b x.etext;
      String.iter (fun c -> if c = '\n' then incr line) x.etext)
    exs;
  Buffer.add_char b '\n';
  Buffer.contents b

let run_native files = run ([ "test"; "--seed"; "1"; "--format"; "json" ] @ files)
let run_melange file = run [ "check"; "--target"; "melange"; "--format"; "json"; file ]

let write dir name text =
  let p = Filename.concat dir name in
  Out_channel.with_open_bin p (fun oc -> output_string oc text);
  p

let init () =
  Run.register "pex: the child runs with a scrubbed environment" (fun () ->
    let keys = Array.to_list (Array.map (fun kv -> List.hd (String.split_on_char '=' kv)) (child_env ())) in
    List.iter (fun k -> Run.eq (List.mem k child_keys) true) keys;
    List.iter
      (fun k -> Run.eq ~show:Fun.id k (if List.exists (fun p -> String.starts_with ~prefix:p k) [ "PG"; "MSSQL"; "NL_" ] then "" else k))
      keys);
  Run.register "pex: list, option and string carry examples" (fun () ->
    let all = examples () in
    List.iter
      (fun f -> Run.eq ~show:string_of_int (min 2 (List.length (List.assoc f all))) 2)
      [ "list.nli"; "option.nli"; "string.nli" ]);
  (* each pure prelude module keeps at least a floor of examples, so a change cannot silently
     drop them *)
  Run.register "pex: the pure prelude modules keep their examples" (fun () ->
    let all = examples () in
    List.iter
      (fun (f, n) ->
        let have = List.length (Option.value (List.assoc_opt f all) ~default:[]) in
        if have < n then failwith (Printf.sprintf "%s: %d examples, expected at least %d" f have n))
      [ ("array.nli", 5); ("atomic.nli", 2); ("base64.nli", 7); ("bounded.nli", 1); ("buffer.nli", 1); ("char.nli", 4); ("date.nli", 7);
        ("datetime.nli", 8); ("decimal.nli", 18); ("deploy.nli", 6); ("digest.nli", 7); ("duration.nli", 7); ("format.nli", 2);
        ("hashtbl.nli", 4); ("html.nli", 3); ("iarray.nli", 2); ("idem.nli", 2); ("instant.nli", 14); ("int.nli", 5);
        ("lazy.nli", 1); ("list.nli", 17); ("mutex.nli", 2); ("option.nli", 3); ("outcome.nli", 3); ("quota.nli", 2);
        ("regex.nli", 34); ("result.nli", 3); ("secret.nli", 3); ("seq.nli", 1); ("sexp.nli", 3); ("stdlib.nli", 5);
        ("stream.nli", 1); ("string.nli", 17); ("tz.nli", 2); ("url.nli", 5); ("yojson.nli", 16) ]);
  (* the capability modules carry examples for their pure items (the rest is covered by OCaml
     unit tests); the same floor rule *)
  Run.register "pex: the capability prelude modules keep their examples" (fun () ->
    let all = examples () in
    List.iter
      (fun (f, n) ->
        let have = List.length (Option.value (List.assoc_opt f all) ~default:[]) in
        if have < n then failwith (Printf.sprintf "%s: %d examples, expected at least %d" f have n))
      [ ("eio.nli", 6); ("web.nli", 17); ("route.nli", 15); ("ui.nli", 14); ("mssql.nli", 2); ("req.nli", 19); ("sql.nli", 11); ("https.nli", 30) ]);
  Run.register "pex: the prelude carries exactly 346 examples, 227 in pure modules and 119 in capability modules" (fun () ->
    let caps = [ "eio.nli"; "web.nli"; "route.nli"; "ui.nli"; "mssql.nli"; "req.nli"; "sql.nli"; "https.nli" ] in
    let count p = List.fold_left (fun n (f, exs) -> if p f then n + List.length exs else n) 0 (examples ()) in
    let cap = count (fun f -> List.mem f caps) and pure = count (fun f -> not (List.mem f caps)) in
    Run.eq ~show:(fun (a, b, c) -> Printf.sprintf "%d total, %d pure, %d capability" a b c) (pure + cap, pure, cap) (346, 227, 119));
  (* every Regex val carries an example keyed to it (an example attaches to the val before it) *)
  Run.register "pex: every regex.nli val has an example" (fun () ->
    let keys = List.map fst (Nl.Env.example_keys ~mname:"Regex" (List.assoc "regex.nli" (examples ()))) in
    let m = Hashtbl.find (Nl.Env.prelude ()).modules "Regex" in
    let vals = List.filter (Hashtbl.mem m.values) m.order in
    Run.eq ~show:string_of_int (List.length vals) 18;
    let bad = List.filter (fun n -> not (List.mem ("Regex." ^ n) keys)) vals in
    if bad <> [] then failwith ("no example: " ^ String.concat " " bad));
  (* every Https val carries an example keyed to it, except the eight capability vals
     (client-of-env, send, Test.client, trust-of-env, client, install, client-of-net, Test.install) *)
  Run.register "pex: every https.nli val but the eight capability vals has an example" (fun () ->
    let keys = List.map fst (Nl.Env.example_keys ~mname:"Https" (List.assoc "https.nli" (examples ()))) in
    let rec vals path (m : Nl.Env.modenv) =
      List.concat_map
        (fun n ->
          match (Hashtbl.find_opt m.values n, Hashtbl.find_opt m.modules n) with
          | Some _, _ -> [ String.concat "." (path @ [ n ]) ]
          | None, Some sub -> vals (path @ [ n ]) sub
          | None, None -> [])
        m.order
    in
    let all = List.sort_uniq compare (vals [ "Https" ] (Hashtbl.find (Nl.Env.prelude ()).modules "Https")) in
    Run.eq ~show:string_of_int (List.length all) 30;
    let caps =
      [ "Https.client-of-env"; "Https.send"; "Https.Test.client"; "Https.trust-of-env"; "Https.client"; "Https.install";
        "Https.client-of-net"; "Https.Test.install" ]
    in
    let bad = List.filter (fun n -> not (List.mem n caps || List.mem n keys)) all in
    if bad <> [] then failwith ("no example: " ^ String.concat " " bad));
  (* the same rule for the three regex-backed String vals *)
  Run.register "pex: String.find?, replace_all and split_on each have an example" (fun () ->
    let keys = List.map fst (Nl.Env.example_keys ~mname:"String" (List.assoc "string.nli" (examples ()))) in
    let bad = List.filter (fun n -> not (List.mem ("String." ^ n) keys)) [ "find?"; "replace_all"; "split_on" ] in
    if bad <> [] then failwith ("no example: " ^ String.concat " " bad));
  Run.register "pex: every eio.nli val without an example takes a capability, a stamp or a Stream.t, or is a fork-join" (fun () ->
    let caps =
      [ "Eio.env"; "Eio.sw"; "Eio.net"; "Eio.clock"; "Eio.source"; "Eio.sink"; "Eio.flow"; "Eio.socket"; "Eio.buf-read";
        "Eio.mono"; "Eio.path"; "Eio.mgr"; "Eio.Disk.t"; "Stream.t" ]
    in
    let stamps = [ "Eio.Mono.stamp"; "Bounded.stamp" ] in
    (* Fiber.map forks too, so an example would need an Eio loop (examples run as plain tests) *)
    let fork_join =
      [ ("Fiber.both", "(-> (-> unit unit) (-> unit unit) unit)"); ("Fiber.all", "(-> (list (-> unit unit)) unit)");
        ("Fiber.map", "(-> (?max_fibers : int) (-> a b) (list a) (list b))") ]
    in
    let anchored = List.filter_map (fun (x : Nl.Nli.example) -> x.eanchor) (List.assoc "eio.nli" (examples ())) in
    let parts t =
      let n = String.length t in
      if not (String.starts_with ~prefix:"(-> " t) then []
      else
        let parts = ref [] and depth = ref 0 and start = ref 4 in
        for i = 4 to n - 2 do
          match t.[i] with
          | '(' | '{' -> incr depth
          | ')' | '}' -> decr depth
          | ' ' when !depth = 0 -> parts := String.sub t !start (i - !start) :: !parts; start := i + 1
          | _ -> ()
        done;
        List.rev (String.sub t !start (n - 1 - !start) :: !parts)
    in
    let params t = match List.rev (parts t) with _ :: ps -> List.rev ps | [] -> [] in
    let result t = match List.rev (parts t) with r :: _ -> r | [] -> t in
    let has hay needle =
      let k = String.length needle in
      let rec go i = i + k <= String.length hay && ((String.sub hay i k = needle && (i + k = String.length hay || not (match hay.[i + k] with '-' | '.' | 'a' .. 'z' -> true | _ -> false))) || go (i + 1)) in
      go 0
    in
    let rec vals path (m : Nl.Env.modenv) =
      List.concat_map
        (fun n ->
          match (Hashtbl.find_opt m.values n, Hashtbl.find_opt m.modules n) with
          | Some v, _ -> [ (String.concat "." (path @ [ n ]), Nl.Ty.to_string (Nl.Ty.instantiate 1 v.scheme)) ]
          | None, Some sub -> vals (path @ [ n ]) sub
          | None, None -> [])
        m.order
    in
    let prelude = Nl.Env.prelude () in
    let eio = vals [] (Hashtbl.find prelude.modules "Eio") and bounded = vals [] (Hashtbl.find prelude.modules "Bounded") in
    let takes l t = List.exists (fun p -> List.exists (has p) l) (params t) in
    List.iter
      (fun (name, t) ->
        if List.exists (has (result t)) stamps && not (takes (caps @ stamps) t) then failwith ("a stamp without a capability: " ^ name ^ " : " ^ t))
      (eio @ bounded);
    List.iter (fun (name, t) -> Run.eq ~show:Fun.id (List.assoc name eio) t) fork_join;
    let bad =
      List.filter_map
        (fun (name, t) ->
          if List.mem name anchored || List.mem_assoc name fork_join || takes (caps @ stamps) t then None else Some (name ^ " : " ^ t))
        eio
    in
    if bad <> [] then failwith (String.concat " | " bad);
    Run.eq (List.length eio >= 70) true);
  (* the three Stdenv items take the capability, so they carry no example *)
  Run.register "pex: Eio.Stdenv.stderr, getenv? and exit take Eio.env and carry no example" (fun () ->
    let keys = List.map fst (Nl.Env.example_keys ~mname:"Eio" (List.assoc "eio.nli" (examples ()))) in
    Run.eq (List.mem "Eio.Stdenv.stderr" keys || List.mem "Eio.Stdenv.getenv?" keys || List.mem "Eio.Stdenv.exit" keys) false;
    let stdenv = Hashtbl.find (Hashtbl.find (Nl.Env.prelude ()).modules "Eio").modules "Stdenv" in
    List.iter
      (fun n -> Run.eq ~show:Fun.id n (if Hashtbl.mem stdenv.values n then n else "missing"))
      [ "stderr"; "getenv?"; "exit" ]);
  Run.register "pex: the examples table, by qualified name, filled at prelude load" (fun () ->
    let tbl = Nl.Env.prelude_examples () in
    Run.eq ~show:(String.concat "|") (Option.value (List.assoc_opt "List.hd?" tbl) ~default:[]) [ "(example (= (List.hd? [1 2]) (Some 1)))" ];
    List.iter
      (fun (file, exs) ->
        List.iter
          (fun (x : Nl.Nli.example) ->
            let m = String.capitalize_ascii (Filename.chop_suffix file ".nli") in
            let key = match x.eanchor with Some a -> (if m = "Stdlib" then a else m ^ "." ^ a) | None -> m in
            Run.eq (List.mem x.etext (Option.value (List.assoc_opt key tbl) ~default:[])) true)
          exs)
      (examples ()));
  Run.register "pex: a module-leading example is keyed by the module, the others by their item" (fun () ->
    let exs src = match Nl.Nli.parse_with_examples ~prelude:true ~file:"m.nli" src with Ok (_, exs) -> exs | Error _ -> failwith "parse" in
    let src = "(example (= (M.f 1) 1))\n(val f : (-> int int))\n(example (= (M.f 2) 2))\n" in
    Run.eq (Nl.Env.example_keys ~mname:"M" (exs src)) [ ("M", "(example (= (M.f 1) 1))"); ("M.f", "(example (= (M.f 2) 2))") ];
    Run.eq (Nl.Env.example_keys ~mname:"" (exs "(example (= (+ 1 1) 2))\n(val g : int)\n(example (= g g))\n"))
      [ ("Stdlib", "(example (= (+ 1 1) 2))"); ("g", "(example (= g g))") ]);
  Run.register "pex: every native prelude example passes under nl test" (fun () ->
    let dir = Testlib.temp_dir "nl-pex" "" in
    let native = List.map (fun (f, exs) -> (f, List.filter (fun (x : Nl.Nli.example) -> not x.emelange) exs)) (examples ()) in
    let files =
      List.filter_map
        (fun (f, exs) -> if exs = [] then None else Some (write dir ("pex_" ^ Filename.chop_suffix f ".nli" ^ ".nl") (placed exs)))
        native
    in
    let n = List.fold_left (fun n (_, exs) -> n + List.length exs) 0 native in
    if n = 0 then failwith "no native prelude examples";
    let code, out = run_native files in
    if code <> 0 then failwith (Printf.sprintf "nl test exited %d:\n%s" code out);
    Run.contains out (Printf.sprintf {|"passed":%d,|} n);
    Run.contains out {|"failed":0|};
    (* each example is named by its .nli position *)
    List.iter
      (fun (f, exs) ->
        List.iter
          (fun (x : Nl.Nli.example) ->
            Run.contains out
              (Printf.sprintf "example Pex_%s:%d:%d" (Filename.chop_suffix f ".nli") x.espan.start.line x.espan.start.col))
          exs)
      native);
  Run.register "pex: the melange-only examples type-check under --target melange and are not run natively" (fun () ->
    let mel = List.concat_map (fun (_, exs) -> List.filter (fun (x : Nl.Nli.example) -> x.emelange) exs) (examples ()) in
    Run.eq ~show:string_of_int (List.length mel) 0;
    let dir = Testlib.temp_dir "nl-pex" "" in
    let probe = "(example (let ((h (lambda ((env : Ui.env)) (Ui.hash env)))) (= (List.length [h]) 1)))\n" in
    let file = write dir "pex_melange.nl" probe in
    let code, out = run_melange file in
    if code <> 0 then failwith (Printf.sprintf "nl check --target melange exited %d:\n%s" code out);
    Run.contains out {|"errors":0|};
    let code, out = run_native [ write dir "pex_probe.nl" probe ] in
    Run.eq (code <> 0) true;
    Run.contains out {|"code":"emit/target-unsupported"|});
  (* negative controls: the two runners fail on a false example and on an ill-typed one *)
  Run.register "pex: a false native example fails the run" (fun () ->
    let dir = Testlib.temp_dir "nl-pex" "" in
    let code, out = run_native [ write dir "pex_bad.nl" "(example (= (List.hd? [1 2]) (Some 2)))\n" ] in
    Run.eq (code <> 0) true;
    Run.contains out {|"failed":1|});
  Run.register "pex: an ill-typed example on a melange-only item is reported by the melange check" (fun () ->
    let dir = Testlib.temp_dir "nl-pex" "" in
    let code, out = run_melange (write dir "pex_melange.nl" "(example (= (Ui.hash 1) \"a\"))\n") in
    Run.eq (code <> 0) true;
    Run.contains out {|"code":"type/|})
