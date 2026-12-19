(* the five prelude modules Instant, Duration, Date, Tz and Datetime on Nl_rt.Time: the zone phantom
   kinds, the deriver hooks and refusals, the phantom-argument rule of the derive walk, emission (phantoms
   dropped) and module mode. *)

let show = String.concat ","
let codes = Testlib.codes
let clean src = Run.eq ~show (codes src) []
let has hay needle = try ignore (Str.search_forward (Str.regexp_string needle) hay 0); true with Not_found -> false
let lacks hay needle = if has hay needle then failwith (Printf.sprintf "unexpected %S in:\n%s" needle hay)
let write path s = Out_channel.with_open_bin path (fun oc -> Out_channel.output_string oc s)
let read path = In_channel.with_open_bin path In_channel.input_all

let messages src = List.map (fun (d : Nl.Diag.t) -> d.message) (Testlib.diags src)

let count hay needle =
  let n = String.length needle in
  let rec go i acc = match String.index_from_opt hay i needle.[0] with
    | None -> acc
    | Some j -> if j + n <= String.length hay && String.sub hay j n = needle then go (j + 1) (acc + 1) else go (j + 1) acc
  in
  go 0 0

let emit src =
  match Nl.Emit_file.file (Testlib.tast_file ~name:"t" src) with Ok o -> o | Error ds -> failwith ("emit: " ^ show (List.map Nl.Diag.code ds))

let modules = [ "Instant"; "Duration"; "Date"; "Tz"; "Datetime" ]
let lib_hook_suffixes = [ "_t_to_yojson"; "_t_of_yojson_row"; "_t_of_req_json"; "_t_to_sexp"; "_t_of_sexp_row"; "_gen_t" ]
(* the weekday's library-only hooks *)
let weekday_lib_hooks =
  List.map (fun s -> "Nl_rt.Time.date_" ^ s)
    [ "weekday_to_yojson"; "weekday_of_yojson_row"; "weekday_of_req_json"; "weekday_to_sexp"; "weekday_of_sexp_row"; "gen_weekday" ]

let init () =
  Run.register "time_nl: prelude files load, every val shimmed and pure" (fun () ->
    List.iter
      (fun m ->
        let src = match List.assoc_opt m Nl.Nli.prelude_files with Some s -> s | None -> failwith ("no prelude " ^ m) in
        let vals = count src "(val " in
        Run.eq ~show:(fun n -> m ^ " " ^ string_of_int n) (count src "(pure)") vals;
        (* plus the type shims into Nl_rt.Time: Instant.t and Duration.t, Date.weekday, Tz.t,
           Datetime.t and Datetime.resolved *)
        let types = match m with "Instant" | "Duration" | "Date" | "Tz" -> 1 | "Datetime" -> 2 | _ -> 0 in
        Run.eq ~show:(fun n -> m ^ " " ^ string_of_int n) (count src "(shim \"Nl_rt.Time.") (vals + types))
      modules;
    clean "(fn f ((s : string)) : string (match (Instant.parse? s) ((Some i) (Instant.to-string i)) (None \"\")))\n");

  Run.register "time_nl: zone_kinds_distinct" (fun () ->
    clean "(fn f ((z : (Tz.t Tz.utc))) : string (Tz.name z))\n(fn g ((u : unit)) : string (f Tz.utc-zone))\n";
    Run.eq ~show (codes "(fn f ((z : (Tz.t Tz.local))) : string (Tz.name z))\n(fn g ((u : unit)) : string (f Tz.utc-zone))\n") [ "type/mismatch" ];
    Run.eq ~show (codes "(fn f ((z : (Tz.t Tz.utc))) : (Tz.t Tz.local) z)\n") [ "type/mismatch" ];
    Run.eq ~show (codes "(fn f ((d : (Datetime.t Tz.utc))) : (Datetime.t Tz.zoned) d)\n") [ "type/mismatch" ];
    Run.eq ~show
      (codes "(fn f ((d : (Datetime.t Tz.zoned))) : int (Datetime.hour d))\n(fn g ((i : Instant.t)) : int (f (Datetime.in-utc i)))\n")
      [ "type/mismatch" ]);

  Run.register "time_nl: no_instant_arith" (fun () ->
    Run.eq ~show (List.sort_uniq compare (codes "(fn f ((a : Instant.t) (b : Instant.t)) : int (+ a b))\n")) [ "type/mismatch" ];
    Run.eq ~show (codes "(fn f ((a : Instant.t) (b : Instant.t)) : Instant.t (Instant.add a b))\n") [ "type/mismatch" ];
    Run.eq ~show (codes "(fn f ((a : Instant.t) (b : Instant.t)) : bool (= a b))\n") [ "type/not-comparable" ];
    clean "(fn f ((a : Instant.t) (b : Duration.t)) : Instant.t (Instant.add a b))\n(fn g ((a : Instant.t) (b : Instant.t)) : Duration.t (Instant.diff a b))\n(fn h ((a : Instant.t) (b : Instant.t)) : bool (Instant.equal-t a b))\n");

  Run.register "time_nl: polymorphic_accessors" (fun () ->
    clean "(fn h ((i : Instant.t)) : int (Datetime.hour (Datetime.in-utc i)))\n";
    clean "(fn h ((z : (Tz.t Tz.zoned)) (i : Instant.t)) : int (Datetime.hour (Datetime.in-zone z i)))\n";
    clean "(fn h ((z : (Tz.t Tz.local)) (i : Instant.t)) : Date.weekday (Datetime.weekday (Datetime.in-zone z i)))\n";
    clean "(fn h ((z : (Tz.t Tz.zoned)) (i : Instant.t)) : (Datetime.t Tz.zoned) (Datetime.in-zone z i))\n");

  Run.register "time_nl: to_basic_utc_only" (fun () ->
    Run.eq ~show (codes "(fn b ((z : (Tz.t Tz.zoned)) (i : Instant.t)) : string (Datetime.to-basic (Datetime.in-zone z i)))\n") [ "type/mismatch" ];
    clean "(fn b ((i : Instant.t)) : string (Datetime.to-basic (Datetime.in-utc i)))\n";
    clean "(fn b ((i : Instant.t)) : string (Datetime.to-basic (Datetime.in-zone Tz.utc-zone i)))\n");

  Run.register "time_nl: phantom_dropped_at_emit" (fun () ->
    let src =
      "(sig S\n  (val h : (-> (Datetime.t z) int))\n  (val u : (-> Instant.t (Datetime.t Tz.utc)))\n  (val l : (-> (Tz.t Tz.zoned) Date.t Duration.t)))\n\
       (fn h ((d : (Datetime.t z))) : int (Datetime.hour d))\n\
       (fn u ((i : Instant.t)) : (Datetime.t Tz.utc) (Datetime.in-utc i))\n\
       (fn l ((z : (Tz.t Tz.zoned)) (d : Date.t)) : Duration.t (Instant.diff (Datetime.start-of-day z (Date.add-days d 1)) (Datetime.start-of-day z d)))\n"
    in
    let o = emit src in
    let mli = Option.value ~default:"" o.mli in
    List.iter
      (fun text ->
        Run.contains text "Nl_rt.Time.datetime";
        Run.contains text "Nl_rt.Time.tz";
        List.iter (lacks text) [ "'z Nl_rt.Time.datetime"; "_ Nl_rt.Time.datetime"; "unit Nl_rt.Time"; "Tz.utc"; "Tz.zoned"; "Instant.t"; "Duration.t"; "Date.t" ])
      [ o.ml; mli ];
    (* Instant.t prints as its shim, a Wide.t; module mode prints it int (module_mode_inlines) *)
    Run.contains o.ml "(i : Nl_rt.Time.instant)";
    Run.contains mli "val u : Nl_rt.Time.instant -> Nl_rt.Time.datetime");

  Run.register "time_nl: resolved_not_gadt" (fun () ->
    let src =
      "(fn e ((r : Datetime.resolved)) : Instant.t (match r ((Datetime.Exact i) i) ((Datetime.Fold a b) a) ((Datetime.Gap i) i)))\n\
       (fn w ((d : Date.t)) : bool (match (Date.weekday d) (Date.Sat true) (Date.Sun true) (_ false)))\n"
    in
    clean src;
    lacks (show (codes src)) "type/gadt-phantom-index";
    let o = emit src in
    Run.contains o.ml "Nl_rt.Time.Exact";
    Run.contains o.ml "Nl_rt.Time.Sat");

  Run.register "time_nl: hooks_found" (fun () ->
    let src = "(type ev (record (at : Instant.t) (d : Date.t) (len : Duration.t)) (derive show eq compare hash yojson sexp of-req-json gen))\n" in
    clean src;
    Run.eq ~show (List.map Nl.Diag.code (Testlib.emit_diags src)) [];
    (* the hooks are found by the existing qualified naming rule *)
    List.iter
      (fun (k, n) -> Run.eq (Nl.Derive_util.fn_name k "Instant.t") n)
      [ ("pp", "Instant.pp-t"); ("equal", "Instant.equal-t"); ("compare", "Instant.compare-t"); ("hash-fold", "Instant.hash-fold-t");
        ("to-yojson", "Instant.t-to-yojson"); ("of-yojson", "Instant.t-of-yojson"); ("of-req-json", "Instant.t-of-req-json");
        ("to-sexp", "Instant.t-to-sexp"); ("of-sexp", "Instant.t-of-sexp"); ("gen", "Instant.gen-t") ];
    (* Date.weekday is module-named the same way, and every hook is in date.nli *)
    let date_src = List.assoc "Date" Nl.Nli.prelude_files in
    List.iter
      (fun (k, n) ->
        Run.eq (Nl.Derive_util.fn_name k "Date.weekday") ("Date." ^ n);
        Run.contains date_src ("(val " ^ n ^ " :"))
      [ ("pp", "pp-weekday"); ("equal", "equal-weekday"); ("compare", "compare-weekday"); ("hash-fold", "hash-fold-weekday");
        ("to-yojson", "weekday-to-yojson"); ("of-yojson", "weekday-of-yojson"); ("of-req-json", "weekday-of-req-json");
        ("to-sexp", "weekday-to-sexp"); ("of-sexp", "weekday-of-sexp"); ("gen", "gen-weekday") ];
    let wsrc = "(type slot (record (day : Date.weekday) (opens : int)) (derive show eq compare hash yojson sexp of-req-json gen))\n" in
    clean wsrc;
    Run.eq ~show (List.map Nl.Diag.code (Testlib.emit_diags wsrc)) [];
    let root = Run.repo_root () in
    let exe = Filename.concat root "nl/_build/default/bin/main.exe" in
    let file = Filename.concat root "nl/tests/unit/prelude/time.nl" in
    let argv = [| exe; "test"; "--seed"; "1"; "--format"; "json"; file |] in
    let ((o, _, e) as p) = Unix.open_process_args_full exe argv (Unix.environment ()) in
    let out = In_channel.input_all o and err = In_channel.input_all e in
    let code = match Unix.close_process_full p with Unix.WEXITED n -> n | _ -> -1 in
    if code <> 0 then failwith (Printf.sprintf "nl test exited %d:\n%s%s" code out err);
    Run.contains out {|"passed":13|};
    Run.contains out {|"failed":0|});

  Run.register "time_nl: datetime_show_eq" (fun () ->
    let src = "(type v (record (w : (Datetime.t Tz.utc)) (z : (Tz.t Tz.zoned))) (derive show))\n(type q (record (wq : (Datetime.t Tz.utc))) (derive show eq compare hash))\n" in
    clean src;
    Run.eq ~show (List.map Nl.Diag.code (Testlib.emit_diags src)) [];
    (* a parameterised record passes its phantom through *)
    clean "(type (p z) (record (w : (Datetime.t z))) (derive show eq))\n");

  Run.register "time_nl: datetime_yojson_refused" (fun () ->
    List.iter
      (fun d ->
        let src = Printf.sprintf "(type v (record (w : (Datetime.t Tz.utc))) (derive %s))\n" d in
        Run.eq ~show (codes src) [ "expand/derive-unsupported" ];
        Run.contains (List.hd (messages src)) "a view is not data: store the instant and the zone name")
      [ "yojson"; "sexp"; "of-req-json"; "gen" ];
    (* refused before the phantom is reached: a parameter or an unknown kind changes nothing *)
    Run.contains (List.hd (messages "(type (v z) (record (w : (Datetime.t z))) (derive yojson))\n")) "a view is not data");

  Run.register "time_nl: tz_eq_refused" (fun () ->
    List.iter
      (fun d ->
        let src = Printf.sprintf "(type v (record (z : (Tz.t Tz.zoned))) (derive %s))\n" d in
        Run.eq ~show (codes src) [ "expand/derive-unsupported" ];
        Run.contains (List.hd (messages src)) "store the zone name")
      [ "eq"; "compare"; "hash"; "yojson"; "sexp"; "of-req-json"; "gen" ];
    clean "(type v (record (z : (Tz.t Tz.zoned))) (derive show))\n");

  Run.register "time_nl: opaque_bypass" (fun () ->
    clean "(type v (record (w : (Datetime.t Tz.utc) (opaque)) (n : int)) (derive show))\n";
    clean "(type v (record (n : int) (w : (option (Datetime.t Tz.utc)) (opaque) (default None))) (derive yojson))\n";
    clean "(type v (record (n : int) (z : (option (Tz.t Tz.zoned)) (opaque) (default None))) (derive eq yojson))\n");

  Run.register "time_nl: root_module_clash" (fun () ->
    List.iter
      (fun m ->
        let src = Printf.sprintf "(module %s\n  (type t int))\n" m in
        Run.eq ~show (codes src) [ "parse/bad-form" ];
        Run.eq (List.hd (messages src)) (Printf.sprintf "`%s` is a prelude module; a root module cannot take its name" m))
      modules;
    (* a nested module may reuse the name *)
    clean "(module X\n  (module Date\n    (type t int)))\n");

  Run.register "time_nl: inline_coverage" (fun () ->
    let table = List.map (fun (e : Nl.Rt_inline.entry) -> e.sym) Nl.Rt_inline.table in
    let lib_hooks =
      List.concat_map (fun m -> List.map (fun s -> "Nl_rt.Time." ^ m ^ s) lib_hook_suffixes) [ "instant"; "duration"; "date" ]
      @ weekday_lib_hooks
    in
    let n =
      List.fold_left
        (fun acc m ->
          let syms = Nl.Rt_inline.symbols_of_text (List.assoc m Nl.Nli.prelude_files) in
          List.iter (fun s -> if not (List.mem s lib_hooks || List.mem s table) then failwith ("no inline entry for " ^ s)) syms;
          acc + List.length syms)
        0 modules
    in
    (* 32 Instant + 31 Duration (their type shims) + 43 Date + 7 Tz + 28 Datetime = 141; Instant and Date hold the sql hooks (2 + 4), Decimal's ten are counted in test_decimal_nl;
       + the tabled to-req-json hooks of Instant, Duration, Date.t and Date.weekday = 145 *)
    Run.eq ~show:string_of_int n 145;
    Run.eq ~show:string_of_int (List.length (List.filter (fun h -> List.mem h table) lib_hooks)) 0);

  Run.register "time_nl: module_mode_inlines" (fun () ->
    let exe = Filename.concat (Run.repo_root ()) "nl/_build/default/bin/main.exe" in
    let nl ~cwd args =
      let out = Testlib.temp_file "nl-time" ".out" and err = Testlib.temp_file "nl-time" ".err" in
      let cmd = Filename.quote_command exe ("emit" :: "--no-refine" :: "--deterministic" :: args) ~stdout:out ~stderr:err in
      let code = Sys.command (Printf.sprintf "cd %s && %s" (Filename.quote cwd) cmd) in
      let o = read out and e = read err in
      Sys.remove out; Sys.remove err;
      (code, o ^ e)
    in
    let setup src =
      let d = Testlib.temp_dir "nl-time-module" "" in
      write (Filename.concat d "m.nl") src;
      Sys.mkdir (Filename.concat d "into") 0o755;
      d
    in
    let src =
      "(fn hours ((rule : string) (d : Date.t)) : int\n\
      \  (match (Tz.of-posix? rule)\n\
      \    ((Some z) (match (Datetime.of-civil? z d 12 0 0) ((Some r) (Datetime.hour (Datetime.in-zone z (Datetime.earliest r)))) (None -1)))\n\
      \    (None -2)))\n\
       (fn stamp ((i : Instant.t)) : string (Datetime.to-basic (Datetime.in-utc i)))\n"
    in
    let d = setup src in
    let code, out = nl ~cwd:d [ "--module"; "m.nl"; "--into"; "into" ] in
    if code <> 0 then failwith (Printf.sprintf "emit --module exited %d:\n%s" code out);
    let into = Filename.concat d "into" in
    let ml = read (Filename.concat into "m.ml") in
    Run.contains ml "module Nl_rt = struct";
    Run.contains ml "tz_of_posix";
    lacks ml "Yojson";
    write (Filename.concat into "dune-project") "(lang dune 3.0)\n";
    write (Filename.concat into "dune") "(library\n (name m))\n";
    (match Nl.Tools.run_build into with Ok () -> () | Error e -> failwith ("dune build: " ^ e ^ "\n" ^ ml));
    (* a user .nli over Tz.t: its OCaml cannot name the module's inlined Nl_rt.Time.tz *)
    let isrc = "(import Zz (ocaml \"zz.nli\"))\n(fn f ((s : string)) : string (Tz.name (Zz.zone s)))\n" in
    let d = setup isrc in
    write (Filename.concat d "zz.nli") "(val zone : (-> string (Tz.t Tz.zoned)))\n";
    let code, out = nl ~cwd:d [ "--module"; "m.nl"; "--into"; "into" ] in
    Run.eq ~show:(fun c -> string_of_int c ^ "\n" ^ out) code 1;
    Run.contains out "emit/runtime-needed";
    Run.contains out "`Zz.zone` mentions `Tz.t`";
    Run.contains out "pass --allow-runtime";
    let code, out = nl ~cwd:d [ "--module"; "m.nl"; "--into"; "into"; "--allow-runtime" ] in
    Run.eq ~show:(fun c -> string_of_int c ^ "\n" ^ out) code 0;
    (* the module's own signature cannot name its inlined Nl_rt.Time.datetime either (as Outcome.t) *)
    let ssrc = "(sig M\n  (val u : (-> Instant.t (Datetime.t Tz.utc))))\n\n(fn u ((i : Instant.t)) : (Datetime.t Tz.utc) (Datetime.in-utc i))\n" in
    let d = setup ssrc in
    let code, out = nl ~cwd:d [ "--module"; "m.nl"; "--into"; "into" ] in
    Run.eq ~show:(fun c -> string_of_int c ^ "\n" ^ out) code 1;
    Run.contains out "`Datetime.t` cannot appear in the signature of an emitted module";
    let d = setup ssrc in
    let code, out = nl ~cwd:d [ "--module"; "m.nl"; "--into"; "into"; "--allow-runtime" ] in
    Run.eq ~show:(fun c -> string_of_int c ^ "\n" ^ out) code 0;
    Run.contains (read (Filename.concat (Filename.concat d "into") "m.mli")) "val u : int -> Nl_rt.Time.datetime";
    (* Datetime.t, Datetime.resolved and Date.weekday likewise; Instant.t is an int and passes *)
    List.iter
      (fun (ty, shown) ->
        let d = setup "(import Zz (ocaml \"zz.nli\"))\n(fn f ((s : string)) : int (match (Zz.g s) (_ 0)))\n" in
        write (Filename.concat d "zz.nli") (Printf.sprintf "(val g : (-> string %s))\n" ty);
        let code, out = nl ~cwd:d [ "--module"; "m.nl"; "--into"; "into" ] in
        match shown with
        | Some s ->
            Run.eq ~show:(fun c -> ty ^ " " ^ string_of_int c ^ "\n" ^ out) code 1;
            Run.contains out (Printf.sprintf "mentions `%s`" s)
        | None -> Run.eq ~show:(fun c -> ty ^ " " ^ string_of_int c ^ "\n" ^ out) code 0)
      [ ("(Datetime.t Tz.utc)", Some "Datetime.t"); ("Datetime.resolved", Some "Datetime.resolved"); ("Date.weekday", Some "Date.weekday");
        ("Instant.t", None) ];
    (* the worst-case import message fits the 160-byte budget, unclipped *)
    let m30 = "Z" ^ String.make 29 'z' and v30 = String.make 30 'v' in
    List.iter
      (fun ty ->
        let d = setup (Printf.sprintf "(import %s (ocaml \"zz.nli\"))\n(fn f ((s : string)) : int (match (%s.%s s) (_ 0)))\n" m30 m30 v30) in
        write (Filename.concat d "zz.nli") (Printf.sprintf "(val %s : (-> string %s))\n" v30 ty);
        let _, out = nl ~cwd:d [ "--module"; "m.nl"; "--into"; "into"; "--format"; "json" ] in
        let msg =
          List.find_map
            (fun l -> match Yojson.Safe.from_string l with
              | `Assoc kv when List.assoc_opt "code" kv = Some (`String "emit/runtime-needed") -> (match List.assoc_opt "message" kv with Some (`String m) -> Some m | _ -> None)
              | _ | (exception _) -> None)
            (String.split_on_char '\n' out)
        in
        match msg with
        | None -> failwith ("no emit/runtime-needed in:\n" ^ out)
        | Some m ->
            if String.length m > 160 then failwith (Printf.sprintf "%d bytes: %s" (String.length m) m);
            Run.contains m "the .nli's OCaml cannot name it")
      [ "Datetime.resolved"; "(Outcome.t int string)" ]);

  (* a user module named like a prelude module owns its types; the derive walk's
     prelude special cases (the phantom drop, every provenance row) do not apply to its heads *)
  Run.register "time_nl: shadowing modules own their types" (fun () ->
    clean "(module X\n  (module Datetime (type (t a) (record (v : a)) (derive show)))\n  (type r (record (x : (Datetime.t int))) (derive show)))\n";
    clean "(module X\n  (module Tz (type t (record (n : int)) (derive eq)))\n  (type r (record (z : Tz.t)) (derive eq)))\n";
    clean "(module X\n  (module Html (type t (record (h : int)) (derive yojson)))\n  (type r (record (p : Html.t)) (derive yojson)))\n";
    (* without such a module the prelude cases still fire *)
    Run.eq ~show (codes "(module X\n  (type r (record (p : Html.t)) (derive yojson)))\n") [ "expand/derive-unsupported" ];
    Run.eq ~show (codes "(module X\n  (type r (record (z : (Tz.t Tz.zoned))) (derive eq)))\n") [ "expand/derive-unsupported" ];
    let root = Run.repo_root () in
    let exe = Filename.concat root "nl/_build/default/bin/main.exe" in
    let file = Filename.concat root "nl/tests/unit/prelude/time-shadow.nl" in
    let argv = [| exe; "test"; "--seed"; "1"; "--format"; "json"; file |] in
    let ((o, _, e) as p) = Unix.open_process_args_full exe argv (Unix.environment ()) in
    let out = In_channel.input_all o and err = In_channel.input_all e in
    let code = match Unix.close_process_full p with Unix.WEXITED n -> n | _ -> -1 in
    if code <> 0 then failwith (Printf.sprintf "nl test exited %d:\n%s%s" code out err);
    Run.contains out {|"passed":1|};
    Run.contains out {|"failed":0|});
  Run.register "time_nl: eio_typing" (fun () ->
    clean "(fn f ((c : Eio.clock)) : Instant.t (Eio.Clock.now c))\n";
    clean "(fn f ((a : Eio.Mono.stamp) (b : Eio.Mono.stamp)) : Duration.t (Eio.Mono.since a b))\n";
    clean "(fn f ((m : Eio.mono)) : Eio.Mono.stamp (Eio.Mono.add (Eio.Mono.now m) (Duration.of-seconds 2)))\n";
    clean "(fn f ((e : Eio.env)) : (option (Tz.t Tz.local)) (Eio.Stdenv.local-zone? e))\n";
    clean "(fn f ((p : Eio.path)) : (option (Tz.t Tz.zoned)) (Eio.Tz.load? p \"America/Chicago\"))\n";
    clean "(fn f ((p : Eio.path)) : (option Instant.t) (Eio.Path.modified? p))\n";
    Run.eq ~show
      (List.sort_uniq compare (codes "(fn f ((m : Eio.mono) (s : Eio.Mono.stamp)) : Duration.t (Instant.diff (Eio.Mono.now m) s))\n"))
      [ "type/mismatch" ]);

  Run.register "time_nl: stamp_refused and not comparable" (fun () ->
    Run.eq ~show (codes "(type r (record (s : Eio.Mono.stamp)) (derive show))\n") [ "expand/derive-unsupported" ];
    Run.eq ~show (codes "(fn f ((a : Eio.Mono.stamp) (b : Eio.Mono.stamp)) : bool (= a b))\n") [ "type/not-comparable" ];
    Run.eq ~show (codes "(fn f ((a : Eio.Mono.stamp) (b : Eio.Mono.stamp)) : bool (< a b))\n") [ "type/not-comparable" ];
    clean "(fn f ((a : Eio.Mono.stamp) (b : Eio.Mono.stamp)) : bool (Eio.Mono.before? a b))\n");

  Run.register "time_nl: Eio.Time.now, Eio.Path.mtime? and Eio.Time.sleep keep their float types" (fun () ->
    clean "(fn f ((c : Eio.clock)) : float (Eio.Time.now c))\n";
    clean "(fn f ((p : Eio.path)) : (option float) (Eio.Path.mtime? p))\n";
    clean "(fn f ((c : Eio.clock)) : unit (Eio.Time.sleep c 0.5))\n");
  (* the type/mismatch hints, the first fix's title *)
  Run.register "time_nl: mismatch_hints" (fun () ->
    let title src =
      match List.filter (fun (d : Nl.Diag.t) -> d.code = "type/mismatch") (Testlib.diags src) with
      | d :: _ -> (
          match d.fixes with
          | f :: _ -> (if f.kind <> Some "rewrite_hint" && not (has f.title "annotate or change") then failwith "kind"); f.title
          | [] -> failwith "no fix")
      | [] -> failwith ("no type/mismatch: " ^ src)
    in
    let fixture = read (Filename.concat (Run.repo_root ()) "nl/tests/unit/time/refused-local-basic.nl") in
    Run.eq ~show:Fun.id (title fixture)
      "`(Datetime.t Tz.local)` is not `(Datetime.t Tz.utc)`: a datetime is a view in one zone; convert the instant, `(Datetime.in-utc (Datetime.instant d))`";
    Run.eq ~show:Fun.id (title "(fn f ((d : (Datetime.t Tz.utc))) : (Datetime.t Tz.zoned) d)\n")
      "`(Datetime.t Tz.utc)` is not `(Datetime.t Tz.zoned)`: a datetime is a view in one zone; convert the instant, `(Datetime.in-zone tz (Datetime.instant d))`";
    (* a zone-kind mismatch has its own text; a zone is not a view *)
    let tz_hint =
      "a zone has a kind: `Tz.utc-zone` is utc, a loaded or POSIX zone is zoned, `Stdenv.local-zone?` is local; take the kind the function needs"
    in
    Run.eq ~show:string_of_int (min 160 (String.length tz_hint)) (String.length tz_hint);
    Run.eq ~show:Fun.id (title "(fn f ((z : (Tz.t Tz.local))) : (Tz.t Tz.utc) z)\n") tz_hint;
    Run.eq ~show:Fun.id
      (title "(fn f ((z : (Tz.t Tz.utc))) : string (Tz.name z))\n(fn g ((z : (Tz.t Tz.zoned))) : string (f z))\n") tz_hint;
    Run.eq ~show:Fun.id
      (title "(fn f ((z : (Tz.t Tz.utc)) (i : Instant.t)) : int (Datetime.hour (Datetime.in-zone z i)))\n(fn g ((z : (Tz.t Tz.local)) (i : Instant.t)) : int (f z i))\n")
      tz_hint;
    Run.eq ~show:Fun.id (title "(fn f ((a : Instant.t) (b : Instant.t)) : Instant.t (Instant.add a b))\n")
      "`Instant.t` is a point and `Duration.t` a length: `Instant.add` a point and a length; `Instant.diff` two points";
    Run.eq ~show:Fun.id (title "(fn f ((a : Duration.t)) : Instant.t a)\n")
      "`Instant.t` is a point and `Duration.t` a length: `Instant.add` a point and a length; `Instant.diff` two points";
    Run.eq ~show:Fun.id (title "(fn f ((d : Date.t)) : Instant.t d)\n")
      "`Date.t` has no zone; from an instant, `(Datetime.date (Datetime.in-zone tz i))`; back, `(Datetime.start-of-day tz d)`";
    Run.eq ~show:Fun.id (title "(fn f ((i : Instant.t)) : Date.t i)\n")
      "`Date.t` has no zone; from an instant, `(Datetime.date (Datetime.in-zone tz i))`; back, `(Datetime.start-of-day tz d)`";
    Run.eq ~show:Fun.id (title "(fn f ((c : Eio.clock)) : Instant.t (Eio.Time.now c))\n")
      "`Eio.Time.now` is float seconds; `Eio.Clock.now` gives an `Instant.t` (`Instant.of-float-seconds?` bridges)";
    Run.eq ~show:Fun.id (title "(fn f ((d : Duration.t)) : float d)\n")
      "`Eio.Time.now` is float seconds; `Eio.Clock.now` gives an `Instant.t` (`Instant.of-float-seconds?` bridges)";
    (* a non-time mismatch keeps the generic hint *)
    Run.eq ~show:Fun.id (title "(fn f ((x : int)) : string x)\n") "annotate or change the expression to string";
    Run.eq ~show:Fun.id (title "(fn f ((x : int)) : Instant.t x)\n") "annotate or change the expression to Instant.t");

  ()

(* comparing two Instant.t values *)
let () =
  Run.register "time_nl: = and < are refused on the abstract Instant.t (type/not-comparable)" (fun () ->
    Run.eq ~show (codes "(fn f ((a : Instant.t) (b : Instant.t)) : bool (= a b))\n") [ "type/not-comparable" ];
    Run.eq ~show (codes "(fn f ((a : Instant.t) (b : Instant.t)) : bool (< a b))\n") [ "type/not-comparable" ];
    Run.eq ~show (codes "(fn f ((a : Instant.t) (b : Instant.t)) : bool (Instant.before? a b))\n") [])
