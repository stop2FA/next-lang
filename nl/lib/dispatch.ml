(* One typed request per command and one [run]: the CLI (bin/main.ml) and
   [nl serve] both go through here, so a command behaves the same whichever way it arrives. *)

type req =
  | Check of { opts : Driver.opts; apply : string option; files : string list }
  | Expand of { opts : Driver.opts; node : string option; depth : int option; raw : bool; step : bool; trace : bool; derive : bool; sql_texts : string option; file : string }
  | Emit of { opts : Driver.opts; out : string option; build : bool; name : string option; module_ : bool; into : string option; allow_runtime : bool; file : string }
  | Type of { opts : Driver.opts; node : string; file : string }
  | Sig of { opts : Driver.opts; target : string }
  | Examples of { opts : Driver.opts; topic : string option; root : string }
  | Vocab of { format : Driver.format; core : bool; json : bool }
  | Fmt of { opts : Driver.opts; check : bool; files : string list }
  | Test of { opts : Driver.opts; name : string option; filter : string option; cases : int option; seed : int option; timeout : float option; keep : string option; serve_dirs : string list; serve_check : bool; files : string list }
  | Audit of { opts : Driver.opts; partial : bool; parallel : bool; refine : bool; provenance : bool; catch : bool; sql : bool; files : string list }
  | Bench_agent of Bench.req
  | Sql_gen of { opts : Driver.opts; describe : string; out : string; authed : string list; root : string option }
  | Scope of { opts : Driver.opts; base : string option; files : string list }
  | Build of {
      opts : Driver.opts; target : Target.t option; file : string option; serve_dir : string option; check : string option; project : string option;
      name : string option; mount : string option; page : string option; assets : string option; tracked : bool;
      native : bool; out : string option }

(* [Usage l]: [l] is the full stderr line (with its "nl: " or "nl audit: " prefix); exit 2 *)
type outcome = Exit of int | Usage of string

(* usage / IO error → [Usage]; any other exception is an internal/ice diagnostic, exit 3 *)
let guard (opts : Driver.opts) t0 f =
  let elapsed () = int_of_float ((Unix.gettimeofday () -. t0) *. 1000.) in
  try Exit (f ()) with
  | Tools.Usage m | Sys_error m -> Usage ("nl: " ^ m)
  | Unix.Unix_error (e, fn, arg) -> Usage (Printf.sprintf "nl: %s: %s %s" fn (Unix.error_message e) arg)
  | e ->
      let d =
        Diag.make ~code:"internal/ice" ~span:Loc.dummy ~path:[]
          (Printf.sprintf "internal error: %s" (Printexc.to_string e))
      in
      Driver.print_diags opts [ d ] ~elapsed_ms:(elapsed ());
      Exit 3

let check_missing files =
  match List.filter (fun f -> not (Source.exists f)) files with
  | [] -> ()
  | f :: _ -> Tools.usage "%s: no such file" f

let run_req = function
  | Fmt { opts; check; files } ->
      let t0 = Unix.gettimeofday () in
      guard opts t0 (fun () ->
          check_missing files;
          Tools.fmt_files opts ~check files)
  | Vocab { format; core; json } ->
      guard { (Driver.default_opts ()) with format } (Unix.gettimeofday ()) (fun () -> Tools.vocab format ~core ~json)
  | Expand { opts; node; depth; raw; step; trace; derive; sql_texts; file } ->
      let t0 = Unix.gettimeofday () in
      guard opts t0 (fun () ->
          check_missing [ file ];
          Tools.expand_file ?sql_texts opts ~node ~depth ~raw ~step ~trace ~derive file)
  | Emit { opts; out; build; name; module_; into; allow_runtime; file } ->
      guard opts (Unix.gettimeofday ()) (fun () ->
          check_missing [ file ];
          Tools.emit_file opts ~out ~build ~name ~module_ ?into ~allow_runtime file)
  | Type { opts; node; file } ->
      guard opts (Unix.gettimeofday ()) (fun () ->
          check_missing [ file ];
          Tools.type_at opts ~node file)
  | Sig { opts; target } -> guard opts (Unix.gettimeofday ()) (fun () -> Tools.sig_of opts target)
  | Examples { opts; topic; root } -> guard opts (Unix.gettimeofday ()) (fun () -> Tools.examples opts ~topic ~root)
  | Test { opts; name; filter; cases; seed; timeout; keep; serve_dirs; serve_check; files } ->
      guard opts (Unix.gettimeofday ()) (fun () ->
          check_missing files;
          Tools.test_files opts ~name ~filter ~cases ~seed ~timeout ~keep ~serve_dirs ~serve_check files)
  | Audit { opts; partial; parallel; refine; provenance; catch; sql; files } ->
      if List.length (List.filter Fun.id [ partial; refine; parallel; provenance; catch; sql ]) <> 1 then
        Usage "nl audit: choose one audit: --partial, --refine, --parallel, --provenance, --catch or --sql"
      else
        guard opts (Unix.gettimeofday ()) (fun () ->
            check_missing files;
            if refine then Tools.audit_refine opts files
            else if parallel then Tools.audit_parallel opts files
            else if provenance then Tools.audit_provenance opts files
            else if sql then Tools.audit_sql opts files
            else if catch then Tools.audit_catch opts files
            else Tools.audit_partial opts files)
  | Bench_agent r ->
      guard { (Driver.default_opts ()) with format = r.format; deterministic = r.deterministic } (Unix.gettimeofday ())
        (fun () -> Bench.run r)
  | Sql_gen { opts; describe; out; authed; root } ->
      let t0 = Unix.gettimeofday () in
      guard opts t0 (fun () ->
          check_missing [ describe ];
          Tools.sql_gen opts ~describe ~out ~authed ~root)
  | Scope { opts; base; files } ->
      guard opts (Unix.gettimeofday ()) (fun () ->
          check_missing files;
          Scope.run opts ~base files)
  | Build { opts; target; file; serve_dir; check; project; name; mount; page; assets; tracked; native = true; out } ->
      (* nl build --native FILE --out DIR; the served-tree flags and --target are refused *)
      guard opts (Unix.gettimeofday ()) (fun () ->
          if serve_dir <> None || check <> None || project <> None || mount <> None || page <> None || assets <> None || tracked
             || target <> None
          then Tools.usage "build --native takes FILE --out DIR [--name LIB]; --serve-dir, --check, --target, --project, --mount, --page, --assets and --tracked belong to a served tree";
          match (file, out) with
          | None, _ -> Tools.usage "build --native needs FILE --out DIR"
          | Some _, None -> Tools.usage "build --native FILE needs --out DIR"
          | Some file, Some out ->
              check_missing [ file ];
              ignore (Tools.library_name ~name (Mlname.file_module file));
              Native.run opts ~name ~out ~file)
  | Build { opts; target; file; serve_dir; check; project; name; mount; page; assets; tracked; native = false; out } ->
      (* [target]: as given (None: melange, the only target with a served tree) *)
      let opts = { opts with target = Option.value target ~default:Target.Melange } in
      guard opts (Unix.gettimeofday ()) (fun () ->
          if out <> None then Tools.usage "build --out DIR needs --native; a served tree is written with --serve-dir DIR";
          match (check, file, serve_dir) with
          | Some dir, _, _ ->
              let d = Driver.default_opts () in
              let build_only =
                file <> None || serve_dir <> None || project <> None || name <> None || mount <> None || page <> None
                || assets <> None || tracked || target <> None || opts.runtime_checks <> d.runtime_checks
                || opts.refine <> d.refine || opts.cache <> d.cache || opts.budget <> d.budget
                || opts.deny_assume <> d.deny_assume || opts.deny_unsafe <> d.deny_unsafe || opts.strict <> d.strict
              in
              if build_only then Tools.usage "build --check DIR takes no FILE and no build flag; the stamp knows its entry";
              Build.check opts ~dir
          | None, None, _ -> Tools.usage "build needs FILE --serve-dir DIR, or --check DIR"
          | None, Some _, None -> Tools.usage "build FILE needs --serve-dir DIR"
          | None, Some file, Some serve_dir ->
              check_missing [ file ];
              let lib = Tools.library_name ~name (Mlname.file_module file) in
              let args =
                { Tree.serve_dir; mount = Option.value mount ~default:"./";
                  page = (match page with Some t -> Tree.Template t | None -> Default); assets; tracked; name = lib; project }
              in
              Build.run opts args ~name ~file)
  | Check { opts; apply; files } ->
      let t0 = Unix.gettimeofday () in
      let elapsed_ms () = int_of_float ((Unix.gettimeofday () -. t0) *. 1000.) in
      guard opts t0 (fun () ->
          check_missing files;
          match apply with
          | Some "machine-applicable" -> Driver.apply_files opts files ~elapsed_ms
          | Some a -> Tools.usage "--apply %s: only machine-applicable is supported" a
          | None ->
              let diags, trust, contracts = Driver.check_files opts files in
              Driver.print_diags ~trust ~contracts opts diags ~elapsed_ms:(elapsed_ms ());
              Driver.exit_code diags opts)

let run req =
  State.reset ();
  run_req req

let method_name = function
  | Check _ -> "check" | Expand _ -> "expand" | Emit _ -> "emit" | Type _ -> "type" | Sig _ -> "sig"
  | Examples _ -> "examples" | Vocab _ -> "vocab" | Fmt _ -> "fmt" | Test _ -> "test" | Audit _ -> "audit"
  | Bench_agent _ -> "bench-agent" | Sql_gen _ -> "sql-gen" | Build _ -> "build" | Scope _ -> "scope"

(* ---- the request as JSON (the request part of the serve cache key) ---- *)

let format_json : Driver.format -> Yojson.Safe.t = function Json -> `String "json" | Text -> `String "text"
let opt f = function Some x -> f x | None -> `Null
let str s = `String s
let strs l = `List (List.map str l)
let int n = `Int n
let bool b = `Bool b

(* every field, in record order *)
let opts_json (o : Driver.opts) : Yojson.Safe.t =
  `Assoc
    ([ ("format", format_json o.format); ("max_diagnostics", int o.max_diagnostics); ("terse", bool o.terse);
      ("deterministic", bool o.deterministic); ("deny_warnings", bool o.deny_warnings); ("strict", bool o.strict);
      ("fmt_check", bool o.fmt_check); ("runtime_checks", bool o.runtime_checks); ("refine", bool o.refine);
      ("cache", bool o.cache); ("budget", opt int o.budget); ("deny_assume", bool o.deny_assume);
      ("deny_unsafe", bool o.deny_unsafe); ("send", bool o.send) ]
    (* only for melange, so an ocaml-target request's JSON and serve-memo key carry no target *)
    @ (match o.target with Target.Ocaml -> [] | Melange -> [ ("target", str "melange") ]))

let canonical req : Yojson.Safe.t =
  let with_opts o fields = `Assoc ((("method", str (method_name req)) :: ("opts", opts_json o) :: fields)) in
  match req with
  | Check { opts; apply; files } -> with_opts opts [ ("apply", opt str apply); ("files", strs files) ]
  | Expand { opts; node; depth; raw; step; trace; derive; sql_texts; file } ->
      (* the key only when set, so a request without it has no sql_texts field *)
      with_opts opts
        ([ ("node", opt str node); ("depth", opt int depth); ("raw", bool raw); ("step", bool step);
          ("trace", bool trace); ("derive", bool derive) ]
        @ (match sql_texts with Some d -> [ ("sql_texts", str d) ] | None -> [])
        @ [ ("file", str file) ])
  | Emit { opts; out; build; name; module_; into; allow_runtime; file } ->
      (* the module-mode keys only when set, so a project-mode request has none of them *)
      let module_keys = if module_ then [ ("module", bool true); ("into", opt str into); ("allow_runtime", bool allow_runtime) ] else [] in
      with_opts opts ([ ("out", opt str out); ("build", bool build); ("name", opt str name) ] @ module_keys @ [ ("file", str file) ])
  | Type { opts; node; file } -> with_opts opts [ ("node", str node); ("file", str file) ]
  | Sig { opts; target } -> with_opts opts [ ("target", str target) ]
  | Examples { opts; topic; root } -> with_opts opts [ ("topic", opt str topic); ("root", str root) ]
  | Vocab { format; core; json } ->
      `Assoc [ ("method", str "vocab"); ("format", format_json format); ("core", bool core); ("json", bool json) ]
  | Fmt { opts; check; files } -> with_opts opts [ ("check", bool check); ("files", strs files) ]
  | Test { opts; name; filter; cases; seed; timeout; keep; serve_dirs; serve_check; files } ->
      with_opts opts
        [ ("name", opt str name); ("filter", opt str filter); ("cases", opt int cases); ("seed", opt int seed);
          ("timeout", opt (fun t -> `Float t) timeout); ("keep", opt str keep); ("serve_dirs", strs serve_dirs); ("serve_check", bool serve_check);
          ("files", strs files) ]
  | Audit { opts; partial; parallel; refine; provenance; catch; sql; files } ->
      with_opts opts
        [ ("partial", bool partial); ("parallel", bool parallel); ("refine", bool refine); ("provenance", bool provenance); ("catch", bool catch);
          ("sql", bool sql);
          ("files", strs files) ]
  | Sql_gen { opts; describe; out; authed; root } ->
      with_opts opts [ ("describe", str describe); ("out", str out); ("authed", strs authed); ("root", opt str root) ]
  | Scope { opts; base; files } -> with_opts opts [ ("base", opt str base); ("files", strs files) ]
  | Build { opts; target; file; serve_dir; check; project; name; mount; page; assets; tracked; native; out } ->
      with_opts opts
        [ ("target", opt (fun t -> str (Target.to_string t)) target); ("file", opt str file); ("serve_dir", opt str serve_dir); ("check", opt str check); ("project", opt str project);
          ("name", opt str name); ("mount", opt str mount); ("page", opt str page); ("assets", opt str assets);
          ("tracked", bool tracked); ("native", bool native); ("out", opt str out) ]
  | Bench_agent r ->
      let driver = function
        | Bench.Claude -> str "claude" | Null -> str "null" | Ref -> str "ref" | Replay d -> `Assoc [ ("replay", str d) ]
      in
      `Assoc
        [ ("method", str "bench-agent"); ("models", strs r.models); ("tasks", opt str r.tasks);
          ("langs", strs (List.map Bench_task.lang_name r.langs)); ("iterations", int r.iterations); ("call_timeout", int r.call_timeout);
          ("driver", driver r.driver); ("record", opt str r.record); ("out", str r.out); ("date", opt str r.date);
          ("format", format_json r.format); ("deterministic", bool r.deterministic); ("probe", bool r.probe);
          ("env_files", `Assoc (List.map (fun (m, p) -> (m, str p)) r.env_files)); ("argv", strs r.argv) ]

(* ---- request properties ---- *)

let opts_of = function
  | Check { opts; _ } | Expand { opts; _ } | Emit { opts; _ } | Type { opts; _ } | Sig { opts; _ }
  | Examples { opts; _ } | Fmt { opts; _ } | Test { opts; _ } | Audit { opts; _ } | Sql_gen { opts; _ }
  | Build { opts; _ } | Scope { opts; _ } -> Some opts
  | Vocab _ | Bench_agent _ -> None

let cacheable req =
  (match opts_of req with Some o -> o.cache | None -> true)
  &&
  match req with
  | Test _ | Bench_agent _ | Sql_gen _ | Build _ -> false
  | Emit { out = Some _; _ } | Emit { module_ = true; _ } -> false
  (* --sql-texts writes files; a memo hit would skip the writing *)
  | Expand { sql_texts = Some _; _ } -> false
  | Fmt { check = false; _ } -> false
  | Check { apply = Some _; _ } -> false
  | _ -> true

let refine_affected = function
  | Check { opts; _ } | Emit { opts; _ } | Build { opts; _ } -> opts.refine
  | Type _ -> true
  | Audit { refine; _ } -> refine
  | _ -> false

let files_written = function
  | Fmt { check = false; files; _ } | Check { apply = Some _; files; _ } -> files
  | _ -> []

let uses_ocamlformat = function Check _ | Emit _ | Build _ -> true | _ -> false
