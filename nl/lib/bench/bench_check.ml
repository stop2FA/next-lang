(* The per-language checker and the hidden-test runs. Nothing here prints: the
   checker's text is captured with Out.capture, and every child's stdout and stderr are merged into
   one pipe by Bench_proc.

   Note: the nl hidden run is a child `nl test`, not an in-process Tools.test_files,
   so a solution whose module initialisation never ends is stopped by the child's timeout, the
   child's stderr lands in hidden.txt, and no Out.capture nests. *)

type verdict = { clean : bool; output : string; codes : string list; exit : int; warnings : int; contracts : Contracts.t }

let solution lang = "solution." ^ Bench_task.ext lang

(* As Dispatch.guard for `nl check`: a usage or I/O error is "nl: <m>", exit 2; any other exception is
   an internal/ice diagnostic, exit 3. *)
let check_nl ~strict () =
  let opts = { (Driver.default_opts ()) with format = Text; deterministic = true; strict } in
  let file = solution Nl in
  let t0 = Unix.gettimeofday () in
  let elapsed_ms () = int_of_float ((Unix.gettimeofday () -. t0) *. 1000.) in
  let codes = ref [] and warnings = ref 0 and contracts = ref Contracts.zero in
  let body () =
    try
      if not (Source.exists file) then Tools.usage "%s: no such file" file;
      let diags, trust, c = Driver.check_files opts [ file ] in
      codes := List.map (fun (d : Diag.t) -> d.code) diags;
      (* counted from the diagnostics, not the printed lines: --max-diagnostics truncates those *)
      warnings := List.length (List.filter (fun (d : Diag.t) -> d.severity = Warning) diags);
      contracts := c;
      Driver.print_diags ~trust ~contracts:c opts diags ~elapsed_ms:(elapsed_ms ());
      Driver.exit_code diags opts
    with
    | Tools.Usage m | Sys_error m ->
        Out.print_endline ("nl: " ^ m);
        2
    | Unix.Unix_error (e, fn, arg) ->
        Out.printf "nl: %s: %s %s\n" fn (Unix.error_message e) arg;
        2
    | Bench_proc.Interrupted as e -> raise e
    | e ->
        let d =
          Diag.make ~code:"internal/ice" ~span:Loc.dummy ~path:[]
            (Printf.sprintf "internal error: %s" (Printexc.to_string e))
        in
        codes := [ d.code ];
        Driver.print_diags opts [ d ] ~elapsed_ms:(elapsed_ms ());
        3
  in
  State.reset ();
  let exit, output = Out.capture body in
  { clean = exit = 0; output; codes = !codes; exit; warnings = !warnings; contracts = !contracts }

let checker ?(strict = false) = function
  | Bench_task.Nl -> check_nl ~strict ()
  | Ocaml ->
      let exit, output = Bench_proc.run ~timeout_s:60 "ocamlfind" [ "ocamlopt"; "-c"; solution Ocaml ] in
      let output =
        if exit = 124 || exit = 137 then (if output = "" || String.ends_with ~suffix:"\n" output then output else output ^ "\n") ^ "timeout\n"
        else output
      in
      { clean = exit = 0; output; codes = []; exit; warnings = 0; contracts = Contracts.zero }

let compiler_fault v = v.exit = 3 || v.exit = 4

(* ---- hidden runs ---- *)

let hidden_dir = "hidden"

(* A fresh hidden/ under the cwd, holding the task's given/*.nli. t.dir must be absolute: this runs after
   the caller's chdir. *)
let fresh_dir (t : Bench_task.t) =
  Bench_driver.rm_rf hidden_dir;
  Sys.mkdir hidden_dir 0o755;
  List.iter
    (fun rel ->
      Bench_driver.write_file
        (Filename.concat hidden_dir (Filename.basename rel))
        (Bench_driver.read_file (Filename.concat t.dir rel)))
    t.nlis

(* The outputs, then "exit <n>" (or "timeout") on its own last line when [code] is not 0. *)
let transcript out code =
  if code = 0 then out
  else
    let out = if out = "" || String.ends_with ~suffix:"\n" out then out else out ^ "\n" in
    out ^ (if code = 124 || code = 137 then "timeout" else Printf.sprintf "exit %d" code) ^ "\n"

let last_line s =
  match List.rev (List.filter (fun l -> String.trim l <> "") (String.split_on_char '\n' s)) with
  | l :: _ -> l
  | [] -> ""

(* The summary line has "ok": true and "tests" = [want]. *)
let summary_ok out ~want =
  match Yojson.Safe.from_string (last_line out) with
  | exception Yojson.Json_error _ -> false
  | j -> (
      let open Yojson.Safe.Util in
      try
        let s = member "summary" j in
        member "ok" s = `Bool true && member "tests" s = `Int want
      with Type_error _ -> false)

(* The `nl check --format json` summary line reports "errors":0. *)
let summary_errors_zero out =
  match Yojson.Safe.from_string (last_line out) with
  | exception Yojson.Json_error _ -> false
  | j -> (
      let open Yojson.Safe.Util in
      try member "errors" (member "summary" j) = `Int 0 with Type_error _ -> false)

(* The task's hidden.ml prints "PASS hidden: <name>" for each check that holds. *)
let pass_lines out =
  List.length (List.filter (String.starts_with ~prefix:"PASS hidden: ") (String.split_on_char '\n' out))

let absolute p = if Filename.is_relative p then Filename.concat (Sys.getcwd ()) p else p

let hidden ?(nl_exe = Sys.executable_name) ?(build_timeout_s = 300) ?(run_timeout_s = 60) (t : Bench_task.t) lang
    ~source =
  fresh_dir t;
  let at = Filename.concat hidden_dir in
  match lang with
  | Bench_task.Nl ->
      (* the final file, a newline, then the task's hidden tests, as one file *)
      Bench_driver.write_file (at "solution.nl") (source ^ "\n" ^ t.hidden_nl);
      (* one nl child in the hidden dir, under the build timeout *)
      let child args = Bench_proc.run ~env:(Tools.dune_env ()) ~cwd:hidden_dir ~timeout_s:build_timeout_s (absolute nl_exe) args in
      let tests () =
        let code, out =
          child
            [ "test"; "--format"; "json"; "--deterministic"; "--no-refine"; "--runtime-checks"; "--filter"; "hidden:";
              "--seed"; "1"; "--timeout"; "10"; "solution.nl" ]
        in
        (code = 0 && summary_ok out ~want:(Bench_task.hidden_count t Nl), transcript out code)
      in
      (match t.hidden_proof_nl with
      | None -> tests ()
      | Some proof ->
          (* refinement ON, so the clients' contracts are proved from the solution's.
             A refine/timeout or any error is a FAIL here, never a harness error. *)
          Bench_driver.write_file (at "proof.nl") (source ^ "\n" ^ proof);
          let pcode, pout = child [ "check"; "--strict"; "--format"; "json"; "--deterministic"; "proof.nl" ] in
          let pok = pcode = 0 && summary_errors_zero pout in
          let tok, ttxt = tests () in
          let ptxt = transcript pout pcode in
          let ptxt = if ptxt = "" || String.ends_with ~suffix:"\n" ptxt then ptxt else ptxt ^ "\n" in
          (pok && tok, ptxt ^ "=== hidden tests ===\n" ^ ttxt))
  | Ocaml ->
      (* (flags (-w -a -short-paths)), not (:standard -w -a): the dev profile's :standard adds
         -strict-sequence, which rejects code the checker's plain `ocamlopt -c` accepted (a non-unit
         statement in a sequence). -short-paths is kept so errors name `'a nelist`, not
         `'a Dune__exe.Solution.nelist`. *)
      Bench_driver.write_file (at "dune-project") "(lang dune 3.0)\n";
      Bench_driver.write_file (at "dune") "(executable (name hidden) (modules solution hidden) (flags (-w -a -short-paths)))\n";
      Bench_driver.write_file (at "solution.ml") source;
      Bench_driver.write_file (at "hidden.ml") t.hidden_ml;
      let code, built =
        Bench_proc.run ~env:(Tools.dune_env ()) ~timeout_s:build_timeout_s "dune"
          [ "build"; "--no-print-directory"; "--root"; hidden_dir; "./hidden.exe" ]
      in
      if code <> 0 then (false, transcript built code)
      else
        let code, ran = Bench_proc.run ~timeout_s:run_timeout_s (at "_build/default/hidden.exe") [] in
        (* exit 0 alone is not a pass: a solution can `exit 0` during its own initialisation *)
        let want = Bench_task.hidden_count t Ocaml and got = pass_lines ran in
        if code = 0 && got <> want then
          let o = built ^ ran in
          (false, (if o = "" || String.ends_with ~suffix:"\n" o then o else o ^ "\n") ^ Printf.sprintf "tests %d of %d\n" got want)
        else (code = 0, transcript (built ^ ran) code)
