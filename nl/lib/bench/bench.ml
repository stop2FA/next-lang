(* nl bench-agent: validation, preflight, the cell loop, resume, the per-cell artefacts and RESULTS.
   All stdout goes through Out. Every path is made absolute before the per-cell chdir, which
   Fun.protect undoes. *)

type driver_kind = Claude | Replay of string | Null | Ref

type req = {
  models : string list;
  tasks : string option;
  langs : Bench_task.lang list;
  iterations : int;
  call_timeout : int;  (* seconds per model call (--call-timeout, default 300) *)
  driver : driver_kind;
  record : string option;
  out : string;
  date : string option;
  format : Driver.format;
  deterministic : bool;
  probe : bool;
  env_files : (string * string) list;  (* (model, path as given) *)
  argv : string list;
}

let default_models = [ "claude-haiku-5-5"; "claude-sonnet-5-5"; "claude-opus-5-5" ]
let usage = Tools.usage
let absolute = Bench_check.absolute
let read = Bench_driver.read_file
let write = Bench_driver.write_file

(* --driver and --replay together; the CLI calls this, so the messages live here. *)
let driver_kind ~driver ~replay =
  match (driver, replay) with
  | "replay", Some d -> Replay d
  | "replay", None -> usage "--driver replay needs --replay DIR"
  | _, Some _ -> usage "--replay DIR needs --driver replay"
  | "claude", None -> Claude
  | "null", None -> Null
  | "ref", None -> Ref
  | d, None -> usage "--driver: unknown driver %s" d

(* One --env-file argument, MODEL=PATH (split at the first '='). *)
let env_file_arg s =
  match String.index_opt s '=' with
  | Some i when i > 0 && i < String.length s - 1 -> (String.sub s 0 i, String.sub s (i + 1) (String.length s - i - 1))
  | _ -> usage "--env-file: expected MODEL=PATH"

(* --call-timeout N: a positive decimal integer of seconds per model call. *)
let default_call_timeout = 300

let call_timeout_arg s =
  match int_of_string_opt s with
  | Some n when n > 0 && s <> "" && String.for_all (fun c -> c >= '0' && c <= '9') s -> n
  | _ -> usage "--call-timeout needs a positive integer"

let model_ok m =
  String.for_all (fun c -> (c >= 'a' && c <= 'z') || (c >= '0' && c <= '9') || c = '.' || c = '-') m

let date_ok s =
  let digit i = s.[i] >= '0' && s.[i] <= '9' in
  String.length s = 10 && s.[4] = '-' && s.[7] = '-' && List.for_all digit [ 0; 1; 2; 3; 5; 6; 8; 9 ]

let validate r =
  List.iter
    (fun m ->
      if m = "" then usage "--models: empty model name"
      else if not (model_ok m) then usage "--models: %s is not a model name ([a-z0-9.-]+)" m)
    r.models;
  if r.models = [] then usage "--models: no model";
  let rec dup = function [] -> () | m :: rest -> if List.mem m rest then usage "--models: duplicate model %s" m else dup rest in
  dup r.models;
  if r.langs = [] then usage "--langs: choose nl, ocaml or both";
  if r.iterations < 1 || r.iterations > 8 then usage "--iterations: %d is not in 1..8" r.iterations;
  (match (r.driver, r.record) with Replay _, Some _ -> usage "--record cannot be used with --driver replay" | _ -> ());
  Option.iter (fun d -> if not (date_ok d) then usage "--date: %s is not YYYY-MM-DD" d) r.date;
  if r.probe && r.driver <> Claude then usage "--probe needs --driver claude";
  List.iteri
    (fun i (m, _) ->
      if not (List.mem m r.models) then usage "--env-file: %s is not in --models" m;
      if List.exists (fun (m', _) -> m' = m) (List.filteri (fun j _ -> j < i) r.env_files) then usage "--env-file: duplicate model %s" m)
    r.env_files;
  if r.env_files <> [] && r.driver <> Claude then usage "--env-file needs --driver claude"

(* Each --env-file read once, before any chdir: (model, ops). Only the path is ever named in an error. *)
let load_envs r =
  List.map
    (fun (m, path) ->
      match read path with
      | exception Sys_error _ -> usage "--env-file: cannot read %s" path
      | text -> (
          match Bench_env.parse ~path text with Ok ops -> (m, ops) | Error e -> usage "--env-file: %s" e))
    r.env_files

let driver_envs envs = List.map (fun (m, ops) -> (m, Bench_env.apply (Bench_env.guarded ops) (Unix.environment ()))) envs

(* ---- preflight ---- *)

let on_path exe =
  let x p = Sys.file_exists p && try Unix.access p [ Unix.X_OK ]; true with Unix.Unix_error _ -> false in
  if String.contains exe '/' then x exe
  else
    List.exists
      (fun d -> d <> "" && x (Filename.concat d exe))
      (String.split_on_char ':' (Option.value (Sys.getenv_opt "PATH") ~default:""))

let runs exe args = on_path exe && try fst (Bench_proc.run ~timeout_s:60 exe args) = 0 with Unix.Unix_error _ -> false

let in_dir d f =
  let old = Sys.getcwd () in
  Sys.chdir d;
  Fun.protect ~finally:(fun () -> Sys.chdir old) f

let need_children () =
  if not (on_path "timeout") then usage "timeout (GNU coreutils) is not on PATH; every child runs under it";
  if not (Sys.file_exists "/bin/sh") then usage "/bin/sh not found"

let need_claude () = if not (runs "claude" [ "--version" ]) then usage "claude --version failed: the claude driver needs it"

let preflight r ~out_arg =
  let tasks =
    Bench_task.select r.tasks (Bench_task.load_all out_arg)
    |> List.map (fun (t : Bench_task.t) -> { t with dir = absolute t.dir })
  in
  if tasks = [] then usage "%s: no tasks" (Filename.concat out_arg "tasks");
  let page = Filename.concat out_arg "pages/ocaml.md" in
  if not (Sys.file_exists page) then usage "%s: no such file (the OCaml page)" page;
  let ocaml_page = read page in
  if r.driver = Ref then
    List.iter
      (fun (t : Bench_task.t) ->
        List.iter
          (fun l ->
            let f = "ref." ^ Bench_task.ext l in
            if not (Sys.file_exists (Filename.concat t.dir f)) then
              usage "%s: no such file (--driver ref)" (List.fold_left Filename.concat out_arg [ "tasks"; t.id; f ]))
          r.langs)
      tasks;
  (match r.driver with
  | Replay d -> if not (Sys.file_exists d && Sys.is_directory d) then usage "--replay %s: no such directory" d
  | _ -> ());
  need_children ();
  if r.driver = Claude then need_claude ();
  if List.mem Bench_task.Ocaml r.langs && not (runs "ocamlfind" [ "ocamlopt"; "-version" ]) then
    usage "ocamlfind ocamlopt -version failed: the OCaml checker needs it";
  if not (runs "dune" [ "--version" ]) then usage "dune --version failed: the hidden runs need it";
  if List.mem Bench_task.Nl r.langs then begin
    (* the nl hidden run's `nl test` builds against nl_rt, found as Tools.dune_env finds it *)
    let rt = try fst (Bench_proc.run ~env:(Tools.dune_env ()) ~timeout_s:60 "ocamlfind" [ "query"; "nl_rt" ]) = 0 with Unix.Unix_error _ -> false in
    if not rt then
      usage "ocamlfind query nl_rt failed: the nl hidden runs need the nl_rt library (run dune build @install, or set NL_RT_LIB to the lib dir holding nl_rt/)";
    let d = Filename.temp_dir "nl-bench-pre" "" in
    let v =
      Fun.protect ~finally:(fun () -> Bench_driver.rm_rf d) @@ fun () ->
      in_dir d @@ fun () ->
      write "solution.nl" "(val x : int 0)\n";
      Bench_check.checker Bench_task.Nl
    in
    if List.mem "refine/solver-missing" v.codes then usage "z3 not found; the nl checker needs it";
    if not v.clean then usage "the nl checker fails on (val x : int 0): %s" (String.trim v.output)
  end;
  (tasks, ocaml_page)

(* ---- one cell ---- *)

type iter = { n : int; tokens : Bench_driver.tokens option; extract : string; clean : bool; duration_ms : int option }

let opt_int = function Some n -> `Int n | None -> `Null
let opt_bool = function Some b -> `Bool b | None -> `Null
let opt_float = function Some f -> `Float f | None -> `Null

let sum_opt l =
  if List.mem None l then None else Some (List.fold_left (fun a x -> a + Option.get x) 0 l)

let cost_of l = match List.filter_map Fun.id l with [] -> None | cs -> Some (List.fold_left ( +. ) 0. cs)

let run_json r ~driver ~page_digest ~base_url (t : Bench_task.t) (c : Bench_report.cell) iters ~cost : Yojson.Safe.t =
  let timing f = if r.deterministic then [] else f () in
  let iter_json i =
    `Assoc
      ([
         ("n", `Int i.n);
         ("tokens", opt_int (Option.map Bench_driver.total i.tokens));
         ( "token_parts",
           match i.tokens with
           | None -> `Null
           | Some k ->
               `Assoc
                 [ ("input", `Int k.input); ("cache_creation", `Int k.cache_creation); ("cache_read", `Int k.cache_read);
                   ("output", `Int k.output) ] );
         ("extract", `String i.extract);
         ("clean", `Bool i.clean);
       ]
      @ timing (fun () -> [ ("duration_ms", opt_int i.duration_ms) ]))
  in
  `Assoc
    ([
       ("task", `String c.task);
       ("model", `String c.model);
       ("lang", `String (Bench_task.lang_name c.lang));
       ("driver", `String driver);
       ("iterations_cap", `Int r.iterations);
       ("iterations", `List (List.map iter_json iters));
       ("iterations_to_green", opt_int c.iterations_to_green);
       ("tokens", opt_int c.tokens);
       ("hidden_tests_pass", opt_bool c.hidden_tests_pass);
       ("codes", `Assoc (List.map (fun (k, n) -> (k, `Int n)) c.codes));
       ("faults", `Int c.faults);
       ("warnings", `Int c.warnings);
       ( "contracts",
         `Assoc [ ("fns", `Int c.contracts.fns); ("contracted", `Int c.contracts.contracted); ("refined_types", `Int c.contracts.refined_types) ] );
       ("task_digest", `String t.digest);
       ("page_digest", `String page_digest);
       ("base_url", match base_url with Some u -> `String u | None -> `Null);
       ("error", match c.error with Some e -> `String e | None -> `Null);
     ]
    @ timing (fun () -> [ ("cost_usd", opt_float cost) ]))

(* The cell from a finished run.json, iff it has no error and the same driver and digests. *)
let reload ~file ~driver ~cap ~page_digest ~base_url (t : Bench_task.t) ~model lang =
  let open Yojson.Safe.Util in
  match Yojson.Safe.from_string (read file) with
  | exception (Yojson.Json_error _ | Sys_error _) -> None
  | j -> (
      let s k v = member k j = `String v in
      try
        if
          member "error" j <> `Null
          || member "iterations_cap" j <> `Int cap
          || not (s "driver" driver && s "task_digest" t.digest && s "page_digest" page_digest
                  && member "base_url" j = (match base_url with Some u -> `String u | None -> `Null) && s "task" t.id && s "model" model
                  && s "lang" (Bench_task.lang_name lang))
        then None
        else
          let iters = to_list (member "iterations" j) in
          let no_block =
            List.length (List.filter (fun i -> String.starts_with ~prefix:"none:" (to_string (member "extract" i))) iters)
          in
          let cell : Bench_report.cell =
            {
              task = t.id;
              model;
              lang;
              iterations_to_green = to_int_option (member "iterations_to_green" j);
              tokens = to_int_option (member "tokens" j);
              cache_read =
                (if to_int_option (member "tokens" j) = None then 0
                 else
                   List.fold_left
                     (fun a i -> a + (match member "token_parts" i with `Assoc _ as p -> to_int (member "cache_read" p) | _ -> 0))
                     0 iters);
              hidden_tests_pass = to_bool_option (member "hidden_tests_pass" j);
              error = None;
              codes = List.map (fun (k, v) -> (k, to_int v)) (to_assoc (member "codes" j));
              tags = t.tags;
              no_block;
              faults = to_int (member "faults" j);
              (* a run.json without the field reads 0 *)
              warnings = (match member "warnings" j with `Int n -> n | _ -> 0);
              contracts =
                (let k n = match member "contracts" j with `Assoc _ as o -> (match member n o with `Int v -> v | _ -> 0) | _ -> 0 in
                 { Contracts.fns = k "fns"; contracted = k "contracted"; refined_types = k "refined_types" });
            }
          in
          Some (cell, to_number_option (member "cost_usd" j))
      with Type_error _ -> None)

let iter_name n suffix = Printf.sprintf "iter-%d.%s" n suffix

let clear cdir =
  Bench_driver.mkdir_p cdir;
  Array.iter
    (fun n ->
      if String.starts_with ~prefix:"iter-" n || n = "hidden.txt" || n = "run.json" then
        Bench_driver.rm_rf (Filename.concat cdir n))
    (Sys.readdir cdir)

let count_codes l =
  List.map (fun c -> (c, List.length (List.filter (( = ) c) l))) (List.sort_uniq compare l)

(* One cell: the check-and-retry loop in a fresh work dir, then the hidden run; writes the cell's artefacts. *)
let run_cell ?base_url r ~(driver : Bench_driver.t) ~page ~page_digest ~cdir (t : Bench_task.t) ~model lang =
  clear cdir;
  let at = Filename.concat cdir in
  let work = Filename.temp_dir "nl-bench" "" in
  Fun.protect ~finally:(fun () -> Bench_driver.rm_rf work) @@ fun () ->
  List.iter (fun rel -> write (Filename.concat work (Filename.basename rel)) (read (Filename.concat t.dir rel))) t.nlis;
  in_dir work @@ fun () ->
  let ext = Bench_task.ext lang in
  let task = Bench_task.text_for t lang in
  let system = Bench_prompt.system_prompt lang ~page:(Bench_prompt.nl_end page) in
  let codes = ref [] and faults = ref 0 in
  let last = ref (0, Contracts.zero) in  (* the final iteration's warnings and contracts *)
  (* (iterations, newest first; the green iteration and its file; the driver error) *)
  let rec loop n previous iters =
    if n > r.iterations then (iters, None, None)
    else
      let prompt = Bench_prompt.assemble ~iteration:n ~strict:(Bench_task.invariants t) lang ~task ~previous in
      let res =
        if String.length system + String.length prompt > Bench_prompt.max_prompt then Error "prompt exceeds 96 KiB"
        else driver.run { task = t.id; model; lang; iter = n; system; prompt }
      in
      Bench_proc.check_interrupt ();
      (* after the interrupt check, so an interrupted cell keeps no file *)
      write (at (iter_name n "prompt")) ("=== system prompt ===\n" ^ system ^ "\n=== user prompt ===\n" ^ prompt);
      match res with
      | Error m ->
          write (at (iter_name n "error")) m;
          (iters, None, Some ("driver: " ^ m))
      | Ok reply ->
          write (at (iter_name n "reply")) reply.text;
          let file, extract, output, clean =
            match Bench_prompt.extract reply.text with
            | Ok src ->
                write (Bench_check.solution lang) src;
                write (at (iter_name n ext)) src;
                let v = Bench_check.checker ~strict:(Bench_task.invariants t) lang in
                Bench_proc.check_interrupt ();
                last := (v.warnings, v.contracts);
                if lang = Bench_task.Nl then begin
                  codes := v.codes @ !codes;
                  if Bench_check.compiler_fault v then incr faults
                end;
                (Some src, "ok", v.output, v.clean)
            | Error k ->
                last := (0, Contracts.zero);
                (None, Printf.sprintf "none:%d" k, Bench_prompt.no_block k ^ "\n", false)
          in
          (* as fed back: the prompt carries the same 8 KiB cut *)
          let output = Bench_prompt.cap 8192 output in
          write (at (iter_name n "txt")) output;
          let it = { n; tokens = reply.tokens; extract; clean; duration_ms = reply.duration_ms } in
          if clean then (it :: iters, Option.map (fun s -> (n, s)) file, None)
          else loop (n + 1) (Some (file, output)) (it :: iters)
  in
  let iters, green, error = loop 1 None [] in
  let iters = List.rev iters in
  let hidden, hidden_txt =
    match (error, green) with
    | Some _, _ -> (None, "not run: driver error\n")
    | None, Some (_, src) ->
        let ok, txt = Bench_check.hidden t lang ~source:src in
        Bench_proc.check_interrupt ();
        (Some ok, txt)
    | None, None -> (Some false, "not run: not green\n")
  in
  let cell : Bench_report.cell =
    {
      task = t.id;
      model;
      lang;
      iterations_to_green = Option.map fst green;
      tokens = (if error = None then sum_opt (List.map (fun i -> Option.map Bench_driver.total i.tokens) iters) else None);
      hidden_tests_pass = hidden;
      error;
      codes = count_codes !codes;
      tags = t.tags;
      no_block = List.length (List.filter (fun i -> i.extract <> "ok") iters);
      cache_read =
        (if error = None && not (List.exists (fun i -> i.tokens = None) iters) then
           List.fold_left (fun a i -> a + (match i.tokens with Some k -> k.cache_read | None -> 0)) 0 iters
         else 0);
      faults = !faults;
      warnings = (if error = None then fst !last else 0);
      contracts = (if error = None then snd !last else Contracts.zero);
    }
  in
  let cost = cost_of (List.map (fun i -> Option.bind i.tokens (fun (k : Bench_driver.tokens) -> k.cost_usd)) iters) in
  write (at "hidden.txt") hidden_txt;
  write (at "run.json") (Yojson.Safe.to_string (run_json r ~driver:driver.name ~page_digest ~base_url t cell iters ~cost) ^ "\n");
  (cell, cost)

(* ---- the run ---- *)

let print_json j =
  Out.print_endline (Yojson.Safe.to_string j);
  flush stdout

let print_line s =
  Out.print_endline s;
  flush stdout

(* Ctrl-C: the running child (in timeout's own process group) gets SIGTERM, the flag sticks, and the
   cell loop re-raises before its next write, so the current cell keeps no run.json and a re-run redoes
   it; exit 130. *)
let with_sigint f =
  let stop _ =
    Bench_proc.interrupted := true;
    Option.iter (fun pid -> try Unix.kill pid Sys.sigterm with Unix.Unix_error _ -> ()) !Bench_proc.current_child;
    raise Bench_proc.Interrupted
  in
  Bench_proc.interrupted := false;
  let old = Sys.signal Sys.sigint (Sys.Signal_handle stop) in
  Fun.protect ~finally:(fun () -> Sys.set_signal Sys.sigint old) @@ fun () ->
  try f () with Bench_proc.Interrupted | Fun.Finally_raised Bench_proc.Interrupted ->
    prerr_endline "nl: bench-agent: interrupted";
    130

let today () =
  let tm = Unix.localtime (Unix.time ()) in
  Printf.sprintf "%04d-%02d-%02d" (tm.tm_year + 1900) (tm.tm_mon + 1) tm.tm_mday

let shell_word a =
  let safe c =
    (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || (c >= '0' && c <= '9') || String.contains "_./=:,@%+-" c
  in
  if a <> "" && String.for_all safe a then a else Filename.quote a

let commit () =
  match Bench_proc.run ~timeout_s:30 "git" [ "rev-parse"; "--short"; "HEAD" ] with
  | 0, s when String.trim s <> "" -> String.trim s
  | _ | (exception Unix.Unix_error _) -> "unknown"

let isolation =
  "`--max-turns 1 --tools \"\" --system-prompt <SYS> --strict-mcp-config --setting-sources project \
   --no-session-persistence`, run in a fresh empty temp directory"

let probe r =
  need_children ();
  need_claude ();
  let d = Bench_driver.claude ~envs:(driver_envs (load_envs r)) ~timeout_s:r.call_timeout () in
  List.iter
    (fun model ->
      let tokens, result =
        match Bench_driver.probe d ~model with
        | Ok rep -> (opt_int (Option.map Bench_driver.total rep.tokens), rep.text)
        | Error m -> (`Null, "error: " ^ m)
      in
      print_json (`Assoc [ ("probe", `Assoc [ ("model", `String model); ("tokens", tokens); ("result", `String result) ]) ]))
    r.models;
  0

let run r =
  validate r;
  let out_arg = r.out in
  let out = absolute r.out in
  if r.probe then probe r
  else
    let envs = load_envs r in
    let base_url m = Option.bind (List.assoc_opt m envs) Bench_env.base_url in
    let tasks, ocaml_page = preflight r ~out_arg in
    let date = match r.date with Some d -> d | None -> today () in
    Bench_driver.mkdir_p (Filename.concat out date);
    let driver =
      let base =
        match r.driver with
        | Claude -> Bench_driver.claude ~envs:(driver_envs envs) ~timeout_s:r.call_timeout ()
        | Replay d -> Bench_driver.replay ~rel:r.deterministic ~dir:(absolute d) ()
        | Null -> Bench_driver.null
        | Ref -> Bench_driver.ref_ ~tasks_dir:(Filename.concat out "tasks")
      in
      match r.record with Some d -> Bench_driver.recording ~dir:(absolute d) base | None -> base
    in
    let langs = List.filter (fun l -> List.mem l r.langs) [ Bench_task.Nl; Bench_task.Ocaml ] in
    let page = function Bench_task.Nl -> Vocab_core.text | Bench_task.Ocaml -> ocaml_page in
    let page_digest l = Bench_task.sha256_hex (page l) in
    let t0 = Unix.gettimeofday () in
    with_sigint @@ fun () ->
    let results =
      List.concat_map
        (fun (t : Bench_task.t) ->
          List.concat_map
            (fun model ->
              List.map
                (fun lang ->
                  let cdir = List.fold_left Filename.concat out [ date; model ^ "-" ^ Bench_task.lang_name lang; t.id ] in
                  let rj = Filename.concat cdir "run.json" in
                  let page_digest = page_digest lang in
                  let cell, cost =
                    match
                      if Sys.file_exists rj then reload ~file:rj ~driver:driver.name ~cap:r.iterations ~page_digest ~base_url:(base_url model) t ~model lang else None
                    with
                    | Some x -> x
                    | None -> run_cell ?base_url:(base_url model) r ~driver ~page:(page lang) ~page_digest ~cdir t ~model lang
                  in
                  (match r.format with
                  | Driver.Json -> print_json (Bench_report.cell_json cell)
                  | Text -> print_line (Bench_report.text_line ~cap:r.iterations cell));
                  (cell, cost))
                langs)
            r.models)
        tasks
    in
    let cells = List.map fst results in
    let bars = Bench_stats.bars cells ~models:r.models ~both_langs:(List.length langs = 2) in
    let name = Printf.sprintf "RESULTS-%s.md" date in
    let meta : Bench_report.meta =
      {
        date;
        commit = (if r.deterministic then "-" else commit ());
        driver = driver.name;
        models = r.models;
        langs;
        iterations = r.iterations;
        task_count = List.length tasks;
        set_digest = Bench_task.set_digest tasks;
        nl_page_sha = page_digest Bench_task.Nl;
        ocaml_page_sha = page_digest Bench_task.Ocaml;
        command = String.concat " " (List.map shell_word r.argv);
        isolation = (if r.driver = Claude then Some isolation else None);
        wall_s = (if r.deterministic then None else Some (Unix.gettimeofday () -. t0));
        cost_usd =
          (if r.deterministic then None
           else if envs = [] then cost_of (List.map snd results)
           else Some (Option.value (cost_of (List.map snd results)) ~default:0.));
        base_urls = List.filter_map (fun (m, _) -> Option.map (fun u -> (m, u)) (base_url m)) envs;
        cost_excluded = List.filter_map (fun (m, _) -> Option.map (fun _ -> m) (base_url m)) envs;
        artefacts_note = None;
        out = out_arg;
        record = r.record;
      }
    in
    write (Filename.concat out name) (Bench_report.results_md meta cells bars);
    let shown = Filename.concat out_arg name in
    (match r.format with
    | Driver.Json ->
        List.iter (fun b -> print_json (Bench_report.bar_json b)) bars;
        let errors = List.length (List.filter (fun (c : Bench_report.cell) -> c.error <> None) cells) in
        print_json (Bench_report.summary_json ~cells:(List.length cells) ~errors ~results:shown)
    | Text ->
        List.iter (fun b -> print_line (Bench_report.bar_text b)) bars;
        print_line ("results: " ^ shown));
    0
