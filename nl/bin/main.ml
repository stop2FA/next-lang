open Cmdliner
open Nl

let files_arg = Arg.(non_empty & pos_all string [] & info [] ~docv:"FILE")

(* cmdliner only: each command builds a Dispatch.req; Dispatch.run does the work *)
let exec req = match Dispatch.run req with Dispatch.Exit n -> n | Usage l -> Printf.eprintf "%s\n" l; 2

let d0 = Driver.default_opts ()

let format_t =
  Arg.(value & opt (enum [ ("json", Driver.Json); ("text", Driver.Text) ]) d0.format
       & info [ "format" ] ~docv:"FMT" ~doc:"Output format: json or text.")

let maxd_t =
  Arg.(value & opt int d0.max_diagnostics & info [ "max-diagnostics" ] ~docv:"N" ~doc:"Maximum diagnostics shown.")

let flag n doc = Arg.(value & flag & info [ n ] ~doc)

let target_t =
  Arg.(value & opt (enum [ ("ocaml", Target.Ocaml); ("melange", Target.Melange) ]) Target.Ocaml
       & info [ "target" ] ~docv:"NAME"
           ~doc:"Compile for the ocaml target (native, the default) or melange (JavaScript for a browser; 11 §5).")

let strict_t = flag "strict" "Report (effect ambient) use and error/string-row (03 §6, §8)."

(* 06 §8: off by default; nl test turns it on (05 §3) *)
let runtime_checks_with default =
  Arg.(value
       & vflag default
           [ (true, info [ "runtime-checks" ] ~doc:"Emit runtime checks for assert, requires and ensures (06 §8).");
             (false, info [ "no-runtime-checks" ] ~doc:"Erase assert, requires and ensures from the emitted code (06 §8; the default except for nl test).") ])

let runtime_checks_t = runtime_checks_with d0.runtime_checks

(* The checkers' options (06 §5, §9; 07 §9), applied to [opts]. *)
let refine_t =
  let set no_refine no_cache budget deny_assume deny_unsafe (o : Driver.opts) =
    { o with refine = not no_refine; cache = not no_cache; budget; deny_assume; deny_unsafe }
  in
  Term.(const set
        $ flag "no-refine" "Skip the refinement checker (06): no z3 is started; emission is unchanged (06 §8)."
        $ flag "no-cache" "Neither read nor write the proof cache (06 §9)."
        $ Arg.(value & opt (some int) None & info [ "budget" ] ~docv:"N"
                 ~doc:"The rlimit of an obligation whose function has no (budget n) (default 5000000, 06 §9).")
        $ flag "deny-assume" "Report every (assume p) as the error refine/assume-denied (06 §5)."
        $ flag "deny-unsafe" "Report every (unsafe_sendable e \"reason\") as the error send/unsafe-denied (07 §9).")

let fmt_run format deterministic check files =
  exec (Fmt { opts = { d0 with format; deterministic }; check; files })

let fmt_cmd =
  let check = flag "check" "Do not write; print a diff and exit 1 if any file differs." in
  Cmd.v (Cmd.info "fmt" ~doc:"Rewrite files in canonical form.")
    Term.(const fmt_run $ format_t $ flag "deterministic" "Omit timing." $ check $ files_arg)

(* ---- vocab ---- *)

let vocab_cmd =
  let run format core json = exec (Vocab { format; core; json }) in
  Cmd.v (Cmd.info "vocab" ~doc:"Print the language vocabulary.")
    Term.(const run $ format_t $ flag "core" "Print the one-page core summary." $ flag "json" "Alias for --format json.")

(* ---- expand ---- *)

let expand_run format deterministic max_diagnostics node depth raw step trace derive sql_texts file =
  exec (Expand { opts = { d0 with format; deterministic; max_diagnostics }; node; depth; raw; step; trace; derive; sql_texts; file })

let expand_cmd =
  let node = Arg.(value & opt (some string) None & info [ "node" ] ~docv:"PATH"
                    ~doc:"Restrict to the form at this source path (comma-separated indices, e.g. 1 or 1,4).") in
  let depth = Arg.(value & opt (some int) None & info [ "depth" ] ~docv:"N" ~doc:"Maximum nested expansion depth.") in
  let sql_texts = Arg.(value & opt (some string) None & info [ "sql-texts" ] ~docv:"DIR"
                         ~doc:"Write the text of every built query literal to DIR/NAME.CASE.sql (DIR is made when absent and must hold no other file).") in
  let file = Arg.(required & pos 0 (some string) None & info [] ~docv:"FILE") in
  Cmd.v (Cmd.info "expand" ~doc:"Print the fully expanded program.")
    Term.(const expand_run $ format_t $ flag "deterministic" "Omit timing." $ maxd_t $ node $ depth
          $ flag "raw" "Strip all hygiene marks (fails if that would capture)."
          $ flag "step" "Apply one expansion step to the chosen node."
          $ flag "trace" "List each expansion after the output (text mode)."
          $ flag "derive" "Print the forms derivers generate instead of (derived T d) stubs." $ sql_texts $ file)

(* ---- emit, type, sig (10 §3); the logic is in Tools ---- *)

let tool_opts ?(target = Target.Ocaml) format deterministic max_diagnostics strict = { d0 with format; deterministic; max_diagnostics; strict; target }

let tool name ~doc term = Cmd.v (Cmd.info name ~doc) term

let file_t = Arg.(required & pos 0 (some string) None & info [] ~docv:"FILE")

let emit_cmd =
  let run format deterministic maxd strict target runtime_checks refine out build name module_ into allow_runtime file =
    let opts = refine { (tool_opts ~target format deterministic maxd strict) with runtime_checks } in
    exec (Emit { opts; out; build; name; module_; into; allow_runtime; file })
  in
  let out = Arg.(value & opt (some string) None & info [ "out" ] ~docv:"DIR"
                   ~doc:"Write a dune project: DIR/src/<mod>.ml[i], the dune files, and DIR/bin/main.ml when the file defines main.") in
  let lib_name = Arg.(value & opt (some string) None & info [ "name" ] ~docv:"LIB"
                    ~doc:"Dune library name for --out (default: the module name in lowercase).") in
  let module_ = flag "module" "Write DIR/<mod>.ml (and DIR/<mod>.mli when the file has a sig) beside existing OCaml, and nothing else; needs --into." in
  let into = Arg.(value & opt (some string) None & info [ "into" ] ~docv:"DIR" ~doc:"With --module: the existing directory to write into.") in
  let allow_runtime =
    flag "allow-runtime" "With --module: reference the nl runtime instead of inlining it, and report the libraries the target then needs."
  in
  tool "emit" ~doc:"Print the OCaml emitted for a file."
    Term.(const run $ format_t $ flag "deterministic" "Omit timing." $ maxd_t $ strict_t $ target_t $ runtime_checks_t $ refine_t $ out
          $ flag "build" "With --out: run dune build and report OCaml errors as emit/ocaml-error." $ lib_name $ module_ $ into $ allow_runtime $ file_t)

(* nl build: FILE --serve-dir DIR writes a served tree; --check DIR verifies one *)
let build_cmd =
  let run format deterministic maxd strict target runtime_checks refine file serve_dir check project name mount page assets tracked native out =
    let opts = refine { (tool_opts format deterministic maxd strict) with runtime_checks } in
    exec (Build { opts; target; file; serve_dir; check; project; name; mount; page; assets; tracked; native; out })
  in
  let target =
    Arg.(value & opt (some (enum [ ("ocaml", Target.Ocaml); ("melange", Target.Melange) ])) None
         & info [ "target" ] ~docv:"NAME" ~doc:"melange (the default and the only target with a served tree; ocaml is refused).")
  in
  let sopt n docv doc = Arg.(value & opt (some string) None & info [ n ] ~docv ~doc) in
  let file = Arg.(value & pos 0 (some string) None & info [] ~docv:"FILE") in
  tool "build"
    ~doc:"Write a melange served tree with its stamp (FILE --serve-dir DIR), verify one (--check DIR), or build a native executable (--native FILE --out DIR)."
    Term.(const run $ format_t $ flag "deterministic" "Omit timing." $ maxd_t $ strict_t $ target $ runtime_checks_t $ refine_t $ file
          $ sopt "serve-dir" "DIR" "The served tree to write: DIR is replaced atomically (absent, empty, or an earlier nl build tree)."
          $ sopt "check" "DIR" "Verify DIR against its stamp and its sources; takes no FILE and no build flag."
          $ sopt "project" "PDIR" "The dune project dir (default DIR.build beside DIR); nl owns its src/ and bin/."
          $ sopt "name" "LIB" "Dune library name and page title (default: the module name in lowercase)."
          $ sopt "mount" "PATH" "URL prefix of the tree in the page, starting and ending with / (default ./)."
          $ sopt "page" "TEMPLATE" "HTML template with exactly one <!-- nl:head --> marker, replaced by the two script tags."
          $ sopt "assets" "ADIR" "A directory copied verbatim to DIR/assets; every file is a stamp input."
          $ flag "tracked" "Write no .gitignore into DIR (the tree is committed)."
          $ flag "native" "Build FILE's main as a native executable in the dune project --out DIR and print its path; the nl_rt that findlib finds (OCAMLPATH, then the switch) must be this compiler's runtime."
          $ sopt "out" "DIR" "With --native: the dune project to write and build (as nl emit --out writes it).")

let type_cmd =
  let run format deterministic maxd strict target node file =
    exec (Type { opts = tool_opts ~target format deterministic maxd strict; node; file })
  in
  let node = Arg.(required & opt (some string) None & info [ "node" ] ~docv:"PATH"
                    ~doc:"Source path of an expression (comma-separated indices, e.g. 1,5,2).") in
  tool "type" ~doc:"Print the type of the expression at a source path, with the locals in scope."
    Term.(const run $ format_t $ flag "deterministic" "Omit timing." $ maxd_t $ strict_t $ target_t $ node $ file_t)

let sig_cmd =
  let run format deterministic maxd strict target = exec (Sig { opts = tool_opts format deterministic maxd strict; target }) in
  let target = Arg.(required & pos 0 (some string) None & info [] ~docv:"FILE|MODULE") in
  tool "sig" ~doc:"Print the exported items of a file or a prelude module."
    Term.(const run $ format_t $ flag "deterministic" "Omit timing." $ maxd_t $ strict_t $ target)

let examples_cmd =
  let run format deterministic maxd strict topic root =
    exec (Examples { opts = tool_opts format deterministic maxd strict; topic; root })
  in
  let topic = Arg.(value & opt (some string) None & info [ "topic" ] ~docv:"T" ~doc:"Only examples with this topic.") in
  let root = Arg.(value & opt string "." & info [ "root" ] ~docv:"DIR" ~doc:"Directory holding examples/.") in
  tool "examples" ~doc:"List the example programs, optionally by topic."
    Term.(const run $ format_t $ flag "deterministic" "Omit timing." $ maxd_t $ strict_t $ topic $ root)

let test_cmd =
  let run format deterministic maxd strict target runtime_checks refine name filter cases seed timeout keep serve_dirs no_serve_check files =
    let opts = refine { (tool_opts ~target format deterministic maxd strict) with runtime_checks } in
    exec (Test { opts; name; filter; cases; seed; timeout; keep; serve_dirs; serve_check = not no_serve_check; files })
  in
  let opt_t c n docv doc = Arg.(value & opt (some c) None & info [ n ] ~docv ~doc) in
  tool "test" ~doc:"Build the files into a dune project and run their tests and properties."
    Term.(const run $ format_t $ flag "deterministic" "Omit timing." $ maxd_t $ strict_t $ target_t $ runtime_checks_with true $ refine_t
          $ opt_t Arg.string "name" "LIB" "Dune library name (default: nl_test_lib)."
          $ opt_t Arg.string "filter" "S" "Run only the tests whose name contains S."
          $ opt_t Arg.int "cases" "N" "Cases per property (default 100)."
          $ opt_t Arg.int "seed" "N" "Seed for properties (default: a fresh draw, reported in the summary)."
          $ opt_t Arg.float "timeout" "SECS" "Per-test timeout (default 10)."
          $ opt_t Arg.string "keep" "DIR" "Write the project to DIR and keep it (default: a temporary directory, removed afterwards)."
          $ Arg.(value & opt_all string [] & info [ "serve-dir" ] ~docv:"DIR"
                   ~doc:"A served tree to check before any test, whatever its inputs (repeatable); trees in . and ./*/ whose stamp lists FILE are checked too.")
          $ flag "no-serve-check" "Check no served tree (the escape hatch for a deliberately frozen tree)."
          $ files_arg)

let audit_cmd =
  let run format deterministic maxd strict target partial parallel refine provenance catch sql no_cache budget files =
    let opts = { (tool_opts ~target format deterministic maxd strict) with cache = not no_cache; budget } in
    exec (Audit { opts; partial; parallel; refine; provenance; catch; sql; files })
  in
  tool "audit"
    ~doc:"Trust reports: --partial lists (partial) functions and their callers; --refine the refinement trust surface; --parallel the unsafe_sendable sites and audited sendable assertions; --provenance the provenance escapes; --catch the catch items of the imported .nli files; --sql the SQL policy escapes."
    Term.(const run $ format_t $ flag "deterministic" "Omit timing." $ maxd_t $ strict_t $ target_t
          $ flag "partial" "List (partial) functions and interop items with their transitive callers."
          $ flag "parallel" "List each unsafe_sendable site and each sendable (audit ..) item of the imported .nli files (07 §9)."
          $ flag "refine" "List each (assume p), refined .nli item used and budget exhaustion (06 §8)."
          $ flag "provenance" "List each Req.unchecked, Html.raw and Secret.reveal call and each audited .nli item used (11 §6)."
          $ flag "catch" "List each item of the imported .nli files carrying (catch ..), with its row and OCaml exceptions (11 §6)."
          $ flag "sql" "List the SQL policy escapes: each (sql-unchecked ..) val and each global-read, link and bodiless procedure clause of the imported policies. Runs no solver and decides no access obligation."
          $ flag "no-cache" "Neither read nor write the proof cache (06 §9)."
          $ Arg.(value & opt (some int) None & info [ "budget" ] ~docv:"N"
                   ~doc:"The rlimit of an obligation whose function has no (budget n) (default 5000000, 06 §9).")
          $ files_arg)

let check_cmd =
  let run format max_diagnostics terse deterministic deny_warnings fmt_check strict target runtime_checks refine apply files =
    let opts = refine { d0 with Driver.format; max_diagnostics; terse; deterministic; deny_warnings; fmt_check; strict; target; runtime_checks } in
    exec (Check { opts; apply; files })
  in
  let apply = Arg.(value & opt (some string) None & info [ "apply" ] ~docv:"LEVEL"
                     ~doc:"Apply every fix of this applicability (machine-applicable), rewrite the file, and recheck.") in
  Cmd.v (Cmd.info "check" ~doc:"Check files: parse, expand, type, rows, totality, refinements and emission.")
    Term.(const run $ format_t $ maxd_t $ flag "terse" "Omit explanations."
          $ flag "deterministic" "Omit timing." $ flag "deny-warnings" "Treat warnings as errors."
          $ flag "fmt-check" "Report non-canonical files."
          $ strict_t $ target_t $ runtime_checks_t $ refine_t
          $ apply $ files_arg)

(* ---- bench-agent; --models and --tasks are parsed and checked by Bench ---- *)

let bench_agent_cmd =
  let run models tasks langs iterations call_timeout driver replay record out date format deterministic probe env_files =
    match (Bench.driver_kind ~driver ~replay, List.map Bench.env_file_arg env_files, Bench.call_timeout_arg call_timeout) with
    | exception Tools.Usage m -> Printf.eprintf "nl: %s\n" m; 2
    | driver, env_files, call_timeout ->
        let langs = List.sort_uniq compare langs in
        let argv = match Array.to_list Sys.argv with _ :: rest -> "nl" :: rest | [] -> [ "nl" ] in
        exec
          (Bench_agent
             { models = String.split_on_char ',' models; tasks; langs; iterations; call_timeout; driver; record; out; date; format;
               deterministic; probe; env_files; argv })
  in
  let opt_s n docv doc = Arg.(value & opt (some string) None & info [ n ] ~docv ~doc) in
  let models = Arg.(value & opt string (String.concat "," Bench.default_models) & info [ "models" ] ~docv:"M,.."
                      ~doc:"Models, in the order cells and bars follow; each matches [a-z0-9.-]+.") in
  let langs = Arg.(value & opt (list (enum [ ("nl", Bench_task.Nl); ("ocaml", Bench_task.Ocaml) ])) [ Bench_task.Nl; Bench_task.Ocaml ]
                     & info [ "langs" ] ~docv:"L,.." ~doc:"Languages: a subset of nl,ocaml.") in
  let iterations = Arg.(value & opt int 8 & info [ "iterations" ] ~docv:"N" ~doc:"Iteration cap, 1 to 8 (default 8).") in
  let call_timeout = Arg.(value & opt string (string_of_int Bench.default_call_timeout) & info [ "call-timeout" ] ~docv:"N"
                            ~doc:"Seconds each model call may take before it is killed (default 300); a positive integer.") in
  let driver = Arg.(value & opt (enum [ ("claude", "claude"); ("replay", "replay"); ("null", "null"); ("ref", "ref") ]) "claude"
                      & info [ "driver" ] ~docv:"D" ~doc:"Model driver: claude, replay, null or ref.") in
  let out = Arg.(required & opt (some string) None & info [ "out" ] ~docv:"DIR"
                   ~doc:"Bench tree (required): reads DIR/tasks and DIR/pages/ocaml.md, writes DIR/RESULTS-<date>.md and DIR/<date>/.") in
  Cmd.v (Cmd.info "bench-agent" ~doc:"Run the agent benchmark: each task, model and language through the check-and-retry loop.")
    Term.(const run $ models
          $ opt_s "tasks" "SPEC" "Task ids and inclusive ranges, e.g. T01,T05-T09 (default all)."
          $ langs $ iterations $ call_timeout $ driver
          $ opt_s "replay" "DIR" "With --driver replay: the recorded replies."
          $ opt_s "record" "DIR" "Record every reply (and its usage) under DIR."
          $ out
          $ opt_s "date" "YYYY-MM-DD" "Run date (default today, local time)."
          $ format_t $ flag "deterministic" "Drop timing, cost and the compiler commit."
          $ flag "probe" "With --driver claude: one probe call per model, printed as {\"probe\":...}; no cells."
          $ Arg.(value & opt_all string [] & info [ "env-file" ] ~docv:"MODEL=PATH"
                   ~doc:"With --driver claude: run MODEL with the environment in the file PATH (K=V, export K=V, unset K lines), e.g. ANTHROPIC_BASE_URL and ANTHROPIC_AUTH_TOKEN. Repeatable; values are never printed or recorded; no cost is reported for MODEL."))

(* ---- sql-gen ---- *)

let sql_gen_cmd =
  let run format deterministic maxd describe out authed root =
    exec (Sql_gen { opts = tool_opts format deterministic maxd false; describe; out; authed; root })
  in
  let describe = Arg.(required & opt (some string) None & info [ "describe" ] ~docv:"FILE" ~doc:"The describe document nl-sql describe wrote.") in
  let out = Arg.(required & opt (some string) None & info [ "out" ] ~docv:"DIR" ~doc:"Write DIR/<name>.nli and DIR/<name>.ml per query.") in
  let authed = Arg.(value & opt_all string [] & info [ "authed" ] ~docv:"DIR=@NAME"
                      ~doc:"Every query whose file is under DIR must contain the placeholder @NAME (repeatable).") in
  let root = Arg.(value & opt (some string) None & info [ "root" ] ~docv:"DIR" ~doc:"Query file paths are taken relative to DIR.") in
  tool "sql-gen" ~doc:"Generate one typed query module (.nli and .ml) per query of a describe document."
    Term.(const run $ format_t $ flag "deterministic" "Omit timing." $ maxd_t $ describe $ out $ authed $ root)

(* ---- scope ---- *)

let scope_cmd =
  let run format deterministic maxd target base files =
    exec (Scope { opts = tool_opts ~target format deterministic maxd false; base; files })
  in
  let base = Arg.(value & opt (some string) None & info [ "base" ] ~docv:"FILE"
                    ~doc:"A saved nl scope snapshot (scope 1, the same --target): print the delta against it.") in
  tool "scope"
    ~doc:"Print the review surface of FILEs as one deterministic snapshot, or with --base the delta against a saved one."
    Term.(const run $ format_t $ flag "deterministic" "Omit timing." $ maxd_t $ target_t $ base $ files_arg)

(* ---- serve ---- *)

let serve_cmd =
  let run no_cache = Serve.main ~cache:(not no_cache) () in
  Cmd.v (Cmd.info "serve" ~doc:"Serve the tool commands as JSON-RPC 2.0 over stdin/stdout (10 §3).")
    Term.(const run $ flag "no-cache" "Neither read nor write the result cache.")

let () =
  let code = Cmd.eval' (Cmd.group (Cmd.info "nl" ~version:"nl 0.0") [ fmt_cmd; vocab_cmd; check_cmd; expand_cmd; emit_cmd; build_cmd; type_cmd; sig_cmd; examples_cmd; test_cmd; audit_cmd; bench_agent_cmd; sql_gen_cmd; scope_cmd; serve_cmd ]) in
  exit (if code = Cmd.Exit.cli_error then 2 else code)
