(* The tool subcommands over Driver's pipeline (10 §3): [nl emit], [nl type], [nl sig].
   Each returns its exit code and prints its result; a usage error raises [Usage] (exit 2). *)

exception Usage of string

let usage fmt = Printf.ksprintf (fun m -> raise (Usage m)) fmt
let elapsed t0 = int_of_float ((Unix.gettimeofday () -. t0) *. 1000.)

(* JSON mode: the file's (non-blocking) diagnostics, the result object, then the summary line.
   Text mode: [text ()] only; warnings are [nl check]'s to report. *)
(* [contracts]: the summed coverage of the files read (10 §2); zero for a tool that reads none *)
let print_result ?trust ?contracts (opts : Driver.opts) ~t0 diags (json : Yojson.Safe.t) (text : unit -> unit) =
  match opts.format with
  | Json -> Driver.print_diags ~result:json ?trust ?contracts opts diags ~elapsed_ms:(elapsed t0)
  | Text -> text ()

let fail ?trust ?contracts opts ~t0 diags =
  Driver.print_diags ?trust ?contracts opts diags ~elapsed_ms:(elapsed t0);
  Driver.exit_code diags opts

let path_json p = `List (List.map (fun i -> `Int i) p)

(* The top-level definition that contains [span] (the emitter's map records a span inside each
   definition): its own span and path. Core tops carry source paths (Driver.analyse). *)
let definition (core : Ast.top list) (span : Loc.span) : Loc.span * int list =
  let inside (t : Ast.top) = t.loc.start.off <= span.start.off && span.stop.off <= t.loc.stop.off in
  match List.find_opt inside core with Some t -> (t.loc, t.path) | None -> (span, [])

(* ---------- nl emit ---------- *)

let read_lines s = String.split_on_char '\n' s

(* [dune build] output -> one emit/ocaml-error (11 §7): the first OCaml error line, at the nl
   definition whose emitted text starts at or before the reported line of [ml_file]. *)
let ocaml_error_of_build ?(siblings = []) ~ml_file ~(map : (Loc.span * (int * int)) list) ~core ~file output : Diag.t =
  let lines = read_lines output in
  let loc_re = Str.regexp {|File "\([^"]*\)", line \([0-9]+\)|} in
  let located =
    List.find_map
      (fun l -> if Str.string_match loc_re l 0 then Some (Str.matched_group 1 l, int_of_string (Str.matched_group 2 l)) else None)
      lines
  in
  let err =
    match List.find_opt (fun l -> String.starts_with ~prefix:"Error" (String.trim l)) lines with
    | Some l -> String.trim l
    | None -> ( match List.find_opt (fun l -> String.trim l <> "") lines with Some l -> String.trim l | None -> "dune build failed")
  in
  match located with
  | Some (f, line) when List.mem_assoc (Filename.basename f) siblings ->
      (* a copied sibling .ml is the user's file, reported at its own path and line *)
      let orig = List.assoc (Filename.basename f) siblings in
      let pos = { Loc.off = 0; line; col = 1 } in
      Diag.make ~code:"emit/ocaml-error" ~span:{ Loc.file = orig; start = pos; stop = pos } ~path:[]
        (Printf.sprintf "OCaml rejected %s, line %d: %s" orig line err)
  | _ ->
  let file_span = { Loc.file; start = Loc.dummy_pos; stop = Loc.dummy_pos } in
  let span =
    match located with
    | Some (f, line) when Filename.basename f = ml_file ->
        List.fold_left (fun acc (s, (l, _)) -> if l <= line then Some s else acc) None map
    | _ -> None
  in
  let span = match span with Some s -> s | None -> ( match map with (s, _) :: _ -> s | [] -> file_span) in
  let where = match located with Some (f, l) -> Printf.sprintf " (%s, line %d)" f l | None -> "" in
  let span, path = definition core span in
  Diag.make ~code:"emit/ocaml-error" ~span ~path
    ~fixes:[ { Diag.title = "report the nl emitter bug"; applicability = Hint; kind = None; cls = Local; edits = [] } ]
    (Printf.sprintf "OCaml rejected the emitted code%s: %s" where err)

(* The environment of a nested dune build: the current one minus the variables that tie a dune to the
   enclosing one (a build started from [dune test] or from inside another build), with OCAMLPATH
   extended so the emitted project finds the installed nl_rt: the install tree beside this executable
   (<prefix>/bin/nl, <prefix>/lib/nl_rt) when present — tried for the resolved executable, for argv[0]
   (dune's install tree symlinks bin/nl to the build tree), and for a build-tree binary
   (_build/default/bin/main.exe beside _build/install/default/lib) — else $NL_RT_LIB. *)
(* [installed] (nl build --native): OCAMLPATH is passed on as the caller set it, so the runtime is the
   one findlib resolves (Native checks its runtime-id), never the install tree beside this executable. *)
let dune_env ?(installed = false) () : string array =
  let drop = [ "INSIDE_DUNE"; "DUNE_ROOT"; "DUNE_BUILD_DIR"; "DUNE_SOURCEROOT" ] in
  let name kv = match String.index_opt kv '=' with Some i -> String.sub kv 0 i | None -> kv in
  let env0 = List.filter (fun kv -> not (List.mem (name kv) drop)) (Array.to_list (Unix.environment ())) in
  if installed then Array.of_list env0 else
  let env = List.filter (fun kv -> name kv <> "OCAMLPATH") env0 in
  let up2 p = Filename.dirname (Filename.dirname p) in
  let exe = Sys.executable_name in
  let argv0 = if Array.length Sys.argv > 0 && String.contains Sys.argv.(0) '/' then [ Sys.argv.(0) ] else [] in
  let candidates =
    List.map (fun p -> Filename.concat (up2 p) "lib") (exe :: argv0)
    @ [ Filename.concat (Filename.dirname (up2 exe)) (Filename.concat "install" (Filename.concat "default" "lib")) ]
  in
  let rt_lib =
    match List.find_opt (fun l -> Sys.file_exists (Filename.concat l "nl_rt/META")) candidates with
    | Some l -> Some l
    | None -> ( match Sys.getenv_opt "NL_RT_LIB" with Some l when l <> "" -> Some l | _ -> None)
  in
  let old = match Sys.getenv_opt "OCAMLPATH" with Some p when p <> "" -> [ p ] | _ -> [] in
  match Option.to_list rt_lib @ old with
  | [] -> Array.of_list env
  | ps -> Array.of_list (env @ [ "OCAMLPATH=" ^ String.concat ":" ps ])

(* [dune build --root dir [alias]] under [dune_env] ([alias]: [@mel] for a melange project); stdout and
   stderr share one pipe. [Error] carries the output. *)
let build_argv ?alias dir = Array.of_list ([ "dune"; "build"; "--root"; dir ] @ Option.to_list alias)

let run_build ?installed ?alias dir =
  let r, w = Unix.pipe ~cloexec:true () in
  let pid = Unix.create_process_env "dune" (build_argv ?alias dir) (dune_env ?installed ()) Unix.stdin w w in
  Unix.close w;
  let ic = Unix.in_channel_of_descr r in
  let out = In_channel.input_all ic in
  close_in ic;
  match Unix.waitpid [] pid with _, Unix.WEXITED 0 -> Ok () | _ -> Error out

(* Library name (11 §5): [--name], else the module name in lowercase. A library named [main]
   would clash with bin/main.ml's own module, so it becomes [main_lib]. *)
let library_name ~name module_name =
  match name with
  | Some n ->
      if n <> "" && (match n.[0] with 'a' .. 'z' -> true | _ -> false)
         && String.for_all (function 'a' .. 'z' | '0' .. '9' | '_' -> true | _ -> false) n
      then if n = "main" then usage "--name main would clash with bin/main.ml" else n
      else usage "--name %s: a library name is lowercase letters, digits and _, starting with a letter" n
  | None -> ( match Mlname.value module_name with "main" -> "main_lib" | n -> n)

(* nl emit's JSON object (10 §3): module, ocaml, map, then [extra] *)
let emit_json (a : Driver.analysis) m (o : Emit_file.output) extra : Yojson.Safe.t =
  let entry (s, (l, c)) =
    `Assoc
      [ ("nl", Diag.span_json (let s, p = definition a.core s in Diag.info s p));
        ("ml", `Assoc [ ("line", `Int l); ("col", `Int c) ]) ]
  in
  `Assoc ([ ("module", `String m); ("ocaml", `String o.ml); ("map", `List (List.map entry o.map)) ] @ extra)

(* nl emit --module FILE --into DIR (11 §5): DIR/<mod>.ml, and DIR/<mod>.mli when the file has a sig,
   overwritten; nothing else is written. JSON: [emit]'s object plus [files] and [runtime]; text: the
   warnings (as nl check prints them), then each written path. Either way, the libraries the module
   links go to stderr as [nl: <mod> links: <libs>] when there are any. *)
let emit_module (opts : Driver.opts) ~into ~allow_runtime file =
  let t0 = Unix.gettimeofday () in
  let src = Driver.read_bytes file in
  let a, r = Driver.check_and_emit_opts ~mode:(Emit_file.Module { into; allow_runtime }) opts ~file src in
  match r with
  | Error () -> fail ~trust:a.trust ~contracts:a.contracts opts ~t0 a.diags
  | Ok o ->
      let base = Filename.concat into (String.uncapitalize_ascii (Mlname.file_module file)) in
      let files = (base ^ ".ml", o.ml) :: (match o.mli with Some s -> [ (base ^ ".mli", s) ] | None -> []) in
      List.iter (fun (p, s) -> Out_channel.with_open_bin p (fun oc -> Out_channel.output_string oc s)) files;
      (* the findlib libraries the target must link, once, as information *)
      if o.links <> [] then prerr_endline (Printf.sprintf "nl: %s links: %s" (Filename.basename base) (String.concat " " o.links));
      let json =
        emit_json a (Mlname.file_module file) o
          [ ("files", `List (List.map (fun (p, _) -> `String p) files));
            ("runtime", `List (List.map (fun s -> `String s) o.runtime)) ]
      in
      print_result ~trust:a.trust ~contracts:a.contracts opts ~t0 a.diags json (fun () ->
          List.iter (fun (d : Diag.t) -> if not (Diag.is_error d) then Out.print_endline (Diag.to_text d)) a.diags;
          List.iter (fun (p, _) -> Out.print_endline p) files);
      0

(* Project mode's sibling OCaml: for each (import X (ocaml "x.nli")), the x.ml and x.mli beside
   x.nli (resolved as the import was, against the importing file's directory) go into src/ unchanged. A missing
   sibling is no error (the module may come from a library); a sibling named like the program's own module is not
   copied over it. The existence probe is traced, so a sibling that appears later changes the
   served tree's stamp. *)
let sibling_sources ~file ~own (imports : Tast.import list) =
  let path rel = Nli.import_path ~file rel in
  let files =
    List.concat_map
      (fun (i : Tast.import) ->
        let base = Filename.remove_extension (path i.inli) in
        List.filter_map
          (fun ext ->
            let p = base ^ ext in
            let name = Filename.basename p in
            if Source.exists p && Filename.remove_extension name <> own then Some ("src/" ^ name, p, Driver.read_bytes p) else None)
          [ ".ml"; ".mli" ])
      imports
  in
  let files = List.sort_uniq (fun (a, p, _) (b, q, _) -> compare (a, p) (b, q)) files in
  (* two different siblings with one basename would be one src/ file: refuse rather than keep one *)
  match List.find_opt (fun (a, p, _) -> List.exists (fun (b, q, _) -> a = b && p <> q) files) files with
  | None -> Ok files
  | Some (dest, p, _) ->
      let q = List.find_map (fun (b, q, _) -> if b = dest && q <> p then Some q else None) files |> Option.get in
      Error
        (Diag.make ~code:"emit/name-collision" ~span:{ Loc.dummy with file } ~path:[]
           (Printf.sprintf "%s and %s would both be copied to %s: rename one module's files" p q dest))

(* The dune project of an emitted file (11 §5): every file to write (relative to the project dir), the
   build alias ([@mel] for melange) and the copied siblings as (src/ basename, original path) for
   [ocaml_error_of_build]. Shared by [nl emit --out] and [nl build]. *)
type project = { files : (string * string) list; alias : string option; siblings : (string * string) list; base : string }

let emit_project_files (opts : Driver.opts) ~name ~file (o : Emit_file.output) (f : Tast.file) : (project, Diag.t) result =
  let m = Mlname.file_module file in
  let base = String.uncapitalize_ascii m in
  let lib = library_name ~name m in
  match sibling_sources ~file ~own:base f.imports with
  | Error d -> Error d
  | Ok siblings ->
      let target = opts.target in
      let requires =
        match Emit_file.findlib_requires ~target f with
        | Ok l -> l
        | Error _ -> assert false (* Emit_file.file returned Ok, so every (require ..) is in the table *)
      in
      let main = Emit_file.has_main ~target f in
      let project, alias =
        match target with
        | Target.Ocaml -> (Dune_gen.project, None)
        | Target.Melange -> (Dune_gen.melange_project, Some "@mel")
      in
      let files =
        project ~name:lib ~requires ~has_main:main
        @ [ ("src/" ^ base ^ ".ml", o.ml) ]
        @ (match o.mli with Some s -> [ ("src/" ^ base ^ ".mli", s) ] | None -> [])
        @ (if main then [ ("bin/main.ml", Emit_file.main_ml ~target ~module_name:(Dune_gen.main_entry ~lib m)) ] else [])
        @ List.map (fun (dest, _, text) -> (dest, text)) siblings
      in
      Ok { files; alias; base; siblings = List.map (fun (dest, orig, _) -> (Filename.basename dest, orig)) siblings }

(* [dune build] of a written project; a failure is one emit/ocaml-error *)
let build_project ?installed ~dir ~file (a : Driver.analysis) (o : Emit_file.output) (p : project) : (unit, Diag.t) result =
  match run_build ?installed ?alias:p.alias dir with
  | Ok () -> Ok ()
  | Error output -> Error (ocaml_error_of_build ~siblings:p.siblings ~ml_file:(p.base ^ ".ml") ~map:o.map ~core:a.core ~file output)

let emit_project (opts : Driver.opts) ~out ~build ~name file =
  let t0 = Unix.gettimeofday () in
  let src = Driver.read_bytes file in
  let a, r = Driver.check_and_emit_opts opts ~file src in
  match (r, a.tast) with
  | Ok o, Some f ->
      let json = emit_json a (Mlname.file_module file) o [] in
      let written =
        match out with
        | None -> Ok ()
        | Some dir -> (
            match emit_project_files opts ~name ~file o f with
            | Error d -> Error d
            | Ok p ->
                Dune_gen.write ~dir p.files;
                if not build then Ok () else build_project ~dir ~file a o p)
      in
      (match written with
      | Error d -> fail ~trust:a.trust ~contracts:a.contracts opts ~t0 (a.diags @ [ d ])
      | Ok () ->
          print_result ~trust:a.trust ~contracts:a.contracts opts ~t0 a.diags json (fun () ->
              if out = None then (
                Out.print_string o.ml;
                Option.iter (fun s -> Out.print_string "--- .mli ---\n"; Out.print_string s) o.mli));
          0)
  | _ -> fail ~trust:a.trust ~contracts:a.contracts opts ~t0 a.diags

(* nl emit (10 §3): print the OCaml, write a dune project ([out]), or write a module ([module_]). *)
let emit_file (opts : Driver.opts) ~out ~build ~name ?(module_ = false) ?into ?(allow_runtime = false) file =
  if module_ && out <> None then usage "`--module` writes files beside existing OCaml; use `--out` for a project";
  if build && out = None then usage "--build needs --out DIR";
  if (not module_) && into <> None then usage "--into needs --module";
  if (not module_) && allow_runtime then usage "--allow-runtime needs --module";
  match (module_, into) with
  | true, None -> usage "--module needs --into DIR"
  | true, Some dir ->
      if not (Sys.file_exists dir && Sys.is_directory dir) then usage "--into %s: no such directory" dir;
      emit_module opts ~into:dir ~allow_runtime file
  | false, _ -> emit_project opts ~out ~build ~name file

(* ---------- nl test ---------- *)

let rec remove_tree path =
  match Unix.lstat path with
  | exception Unix.Unix_error _ -> ()
  | { st_kind = S_DIR; _ } ->
      Array.iter (fun e -> remove_tree (Filename.concat path e)) (Sys.readdir path);
      (try Unix.rmdir path with Unix.Unix_error _ -> ())
  | _ -> ( try Sys.remove path with Sys_error _ -> ())

(* Checks and emits every file, builds one dune project holding them all (library [name], default
   nl_test_lib) and runs its test runner (05 §1-2, 10 §3). Check-phase diagnostics (warnings) print
   first, then the runner's own lines and summary, relayed unchanged. A file with an error stops
   before any build, with the usual check output. A served tree a file feeds that fails its check
   (or one named by [serve_dirs]) is reported before any check or test. *)
let test_files (opts : Driver.opts) ~name ~filter ~cases ~seed ~timeout ~keep ~serve_dirs ~serve_check files : int =
  let t0 = Unix.gettimeofday () in
  (* tests run under the ocaml target; melange drops them *)
  if opts.target = Target.Melange then
    fail opts ~t0
      (List.map
         (fun file ->
           Diag.make ~code:"emit/target-unsupported" ~span:{ Loc.dummy with file } ~path:[]
             "`nl test` runs under the ocaml target; tests are dropped under `--target melange`")
         files)
  else
  match List.find_map (fun file -> Tree_guard.guard ~serve_dirs ~serve_check ~file) files with
  | Some d -> fail opts ~t0 [ d ]
  | None ->
  let lib = match name with Some _ -> library_name ~name "" | None -> "nl_test_lib" in
  let checked =
    List.map
      (fun file ->
        let a, r = Driver.check_and_emit_opts opts ~file (Driver.read_bytes file) in
        (file, a, r))
      files
  in
  let diags = Diag.sort (List.concat_map (fun (_, (a : Driver.analysis), _) -> a.diags) checked) in
  let trust = List.fold_left (fun t (_, (a : Driver.analysis), _) -> Diag.add_trust t a.trust) Diag.no_trust checked in
  let contracts = List.fold_left (fun c (_, (a : Driver.analysis), _) -> Contracts.add c a.contracts) Contracts.zero checked in
  let emitted =
    List.filter_map
      (fun (file, (a : Driver.analysis), r) ->
        match (r, a.tast) with Ok o, Some f -> Some (file, a, o, f) | _ -> None)
      checked
  in
  if List.exists Diag.is_error diags || List.length emitted <> List.length files then fail ~trust ~contracts opts ~t0 diags
  else begin
    let bases = List.map (fun (file, _, _, _) -> String.uncapitalize_ascii (Mlname.file_module file)) emitted in
    List.iteri
      (fun i b -> if List.exists (( = ) b) (List.filteri (fun j _ -> j < i) bases) then usage "two files define module %s" b)
      bases;
    let requires =
      List.sort_uniq String.compare
        (List.concat_map
           (fun (_, _, _, f) ->
             match Emit_file.findlib_requires f with
             | Ok l -> l
             | Error _ -> assert false (* Emit_file.file returned Ok, so every (require ..) is in the table *))
           emitted)
    in
    let modules = List.map2 (fun b (_, _, (o : Emit_file.output), _) -> (b, o.ml, o.mli)) bases emitted in
    let dir, temp =
      match keep with Some d -> (d, false) | None -> (Filename.temp_dir "nl-test" "", true)
    in
    (* --keep DIR: an earlier run's modules would be built and linked too (-linkall registers their
       tests), so its src/ and test/ are cleared; _build stays for speed. A non-empty DIR that is
       not an nl test project is refused rather than written into. *)
    (if (not temp) && Sys.file_exists dir then
       let is_dir = try Sys.is_directory dir with Sys_error _ -> false in
       if not is_dir then usage "--keep %s: not a directory" dir
       else if Sys.readdir dir <> [||] then
         let read f = try Some (In_channel.with_open_bin (Filename.concat dir f) In_channel.input_all) with Sys_error _ -> None in
         let has_name =
           match read "dune-project" with
           | None -> false
           | Some t -> (
               try ignore (Str.search_forward (Str.regexp_string (Printf.sprintf "(name %s)" lib)) t 0); true
               with Not_found -> false)
         in
         let runner_ok = read "test/run.ml" = Some "let () = Nl_rt.Test.main ()\n" in
         if has_name && runner_ok then (
           remove_tree (Filename.concat dir "src");
           remove_tree (Filename.concat dir "test"))
         else
           usage "--keep %s: directory is not empty and is not an earlier nl test project (missing marker: %s)" dir
             (match (has_name, runner_ok) with
              | false, false -> Printf.sprintf "dune-project (name %s) and test/run.ml runner" lib
              | false, true -> Printf.sprintf "dune-project (name %s)" lib
              | _ -> "test/run.ml runner"));
    Fun.protect
      ~finally:(fun () -> if temp then remove_tree dir)
      (fun () ->
        Dune_gen.write ~dir (Dune_gen.test_project ~name:lib ~requires ~modules);
        match run_build dir with
        | Error output ->
            (* the module whose file dune names, else the first *)
            let culprit =
              match
                List.find_opt
                  (fun (b, _) ->
                    try ignore (Str.search_forward (Str.regexp_string ("src/" ^ b ^ ".ml")) output 0); true
                    with Not_found -> false)
                  (List.combine bases emitted)
              with
              | Some c -> c
              | None -> List.hd (List.combine bases emitted)
            in
            let b, (file, a, o, _) = culprit in
            let d = ocaml_error_of_build ~ml_file:(b ^ ".ml") ~map:o.map ~core:a.core ~file output in
            fail ~trust ~contracts opts ~t0 (diags @ [ d ])
        | Ok () ->
            (match opts.format with
            | Json -> List.iter (fun d -> Out.print_endline (Yojson.Safe.to_string (Diag.to_json ~terse:opts.terse d))) diags
            | Text -> List.iter (fun d -> Out.print_endline (Diag.to_text d)) diags);
            let args =
              [ "run.exe"; "--format"; (match opts.format with Json -> "json" | Text -> "text") ]
              @ (match filter with Some f -> [ "--filter"; f ] | None -> [])
              @ (match cases with Some n -> [ "--cases"; string_of_int n ] | None -> [])
              @ (match seed with Some n -> [ "--seed"; string_of_int n ] | None -> [])
              @ match timeout with Some t -> [ "--timeout"; string_of_float t ] | None -> []
            in
            let exe = Filename.concat dir "_build/default/test/run.exe" in
            Out.run_child exe (Array.of_list args))
  end

(* ---------- nl type ---------- *)

let parse_path s =
  try List.map (fun x -> int_of_string (String.trim x)) (String.split_on_char ',' s)
  with Failure _ -> usage "bad --node path %S (expected comma-separated integers)" s

(* The locals in scope at the node, innermost first, once per name, at most 8 (as [env] in
   diagnostics, 10 §1), and the node's type. One printer names the type variables of all of
   them, outermost binding first, so that a variable has one name across the answer. *)
let type_and_env ty locals =
  let seen = ref [] in
  let env =
    List.filter (fun (n, _) -> if List.mem n !seen then false else (seen := n :: !seen; true)) locals
    |> List.filteri (fun i _ -> i < 8)
  in
  match List.rev (Ty.to_strings (List.rev_map snd env @ [ ty ])) with
  | t :: env_strs -> (t, List.combine (List.map fst env) env_strs)
  | [] -> assert false

let type_at (opts : Driver.opts) ~node file =
  let t0 = Unix.gettimeofday () in
  let target = parse_path node in
  let src = Driver.read_bytes file in
  let p = { Infer.target = target; hit = None } in
  Infer.probe := Some p;
  let a = Fun.protect ~finally:(fun () -> Infer.probe := None) (fun () -> Driver.analyse ~strict:opts.strict ~target:opts.target ~file src) in
  if a.tast = None then fail ~trust:a.trust ~contracts:a.contracts opts ~t0 a.diags
  else
    match p.hit with
    | None -> usage "--node %s: no expression at that path" node
    | Some (te, locals) ->
        let ty, env = type_and_env te.ty locals in
        (* the refinement the checker knows of a local variable there (06; z3 only for a κ) *)
        let refinement =
          let ro = { Refine.rlimit = Option.value opts.budget ~default:Refine.default_opts.rlimit; cache = opts.cache } in
          Option.bind a.tast (fun f -> Refine.refinement_at ~measures:(Ast.measure_names a.core) ~src ~target:opts.target ro f target)
        in
        let json =
          `Assoc
            ([ ("path", path_json target); ("type", `String ty) ]
            @ (match refinement with Some r -> [ ("refinement", `String r) ] | None -> [])
            @ [ ("env", `List (List.map (fun (n, t) -> `Assoc [ ("name", `String n); ("type", `String t) ]) env)) ])
        in
        print_result ~trust:a.trust ~contracts:a.contracts opts ~t0 a.diags json (fun () ->
            Out.print_endline ty;
            Option.iter (fun r -> Out.printf "  refinement %s\n" r) refinement;
            List.iter (fun (n, t) -> Out.printf "  %s : %s\n" n t) env);
        0

(* ---------- nl sig ---------- *)

type item = { name : string; kind : string; ty : string; examples : string list }

let ast_ty = Ast.ty_text
let tydef_text = Ast.tydef_text

(* (type head def?) in 02 syntax *)
let type_text name params (def : string option) =
  let head = if params = [] then name else "(" ^ String.concat " " (name :: params) ^ ")" in
  "(type " ^ head ^ match def with Some d -> " " ^ d ^ ")" | None -> ")"

let one_line s = String.concat " " (String.split_on_char '\n' s)

(* An example as nl vocab/sig print it: the bare expression of an (example EXPR) form's text. *)
let example_expr t =
  let t = String.trim t and kw = "(example" in
  let n = String.length t and k = String.length kw in
  if String.starts_with ~prefix:kw t && n > k + 1 && t.[n - 1] = ')' && Lexer.is_delim t.[k] then String.trim (String.sub t k (n - k - 1))
  else t

(* The prelude's examples of qualified name [n] (List.hd?), bare, in file order (Env.prelude_examples). *)
let prelude_examples_of n =
  match List.assoc_opt n (Env.prelude_examples ()) with Some l -> List.map example_expr l | None -> []

(* One-line signature text of module-like items: (sig (val f : T) (type t) ..) *)
let tparams n = List.init n (fun i -> String.make 1 (Char.chr (Char.code 'a' + (i mod 26))))

let sig_item_text = function
  | Tast.SigVal (n, s, _) -> Some ("(val " ^ n ^ " : " ^ Ty.to_string s.body ^ ")")
  | SigMeasure (n, s, _, _) -> Some ("(measure " ^ n ^ " : " ^ Ty.to_string s.body ^ ")")
  | SigType (n, arity, def, _, _) -> Some (type_text n (tparams arity) (Option.map tydef_text def))
  | SigInvariant _ -> None

let sig_item_texts items = List.filter_map sig_item_text items

let body_item_texts (tops : Tast.top list) =
  List.concat_map
    (function
      | Tast.TFn fs -> List.map (fun (g : Tast.fn) -> "(val " ^ g.name ^ " : " ^ Ty.to_string g.scheme.body ^ ")") fs
      | TMeasure g -> [ "(measure " ^ g.name ^ " : " ^ Ty.to_string g.scheme.body ^ ")" ]
      | TVal { name; ty; _ } -> [ "(val " ^ name ^ " : " ^ Ty.to_string ty ^ ")" ]
      | TType ds -> List.map (fun (d : Ast.tydecl) -> type_text d.tname.name d.tparams (Some (tydef_text d.tdef))) ds
      | _ -> [])
    tops

let sig_text items = "(" ^ String.concat " " ("sig" :: items) ^ ")"
let declared_or_body sg body = match sg with Some l -> sig_item_texts l | None -> body_item_texts body

let module_type (tops : Tast.top list) kind name =
  List.find_map
    (fun (t : Tast.top) ->
      match (kind, t) with
      | "module", TModule m when m.name = name -> Some (sig_text (declared_or_body m.sg m.body))
      | "sig", TSig m when m.name = name -> Some (sig_text (sig_item_texts m.items))
      | "functor", TFunctor m when m.name = name ->
          let param (p, sn, items) =
            "(" ^ p ^ " " ^ (match sn with Some s -> s | None -> sig_text (sig_item_texts items)) ^ ")"
          in
          Some ("(functor (" ^ String.concat " " (List.map param m.params) ^ ") " ^ sig_text (declared_or_body m.sg m.body) ^ ")")
      | _ -> None)
    tops

let file_items ~file ~src (a : Driver.analysis) (f : Tast.file) =
  let scheme_of n =
    List.find_map
      (function
        | Tast.TFn fs -> List.find_map (fun (g : Tast.fn) -> if g.name = n then Some (Ty.to_string g.scheme.body) else None) fs
        | TMeasure g when g.name = n -> Some (Ty.to_string g.scheme.body)
        | TVal { name; ty; _ } when name = n -> Some (Ty.to_string ty)
        | _ -> None)
      f.tops
  in
  let mod_item off kind (name : Ast.ident) =
    match module_type f.tops kind name.name with
    | Some ty -> [ (off, { name = name.name; kind; ty; examples = [] }) ]
    | None -> []
  in
  let text (l : Loc.span) =
    if l.file = file && l.start.off >= 0 && l.stop.off <= String.length src && l.start.off <= l.stop.off then
      String.sub src l.start.off (l.stop.off - l.start.off)
    else ""
  in
  (* each definition; an (example EXPR) goes to the nearest preceding one, a file-leading one to the module.
     The text is the (example ..) form as written: the expanded expression's span may be a macro template's *)
  let leading = ref [] in
  let defs =
    List.fold_left
      (fun acc (t : Ast.top) ->
        let at x = (t.loc.start.off, x) in
        match t.t with
        | Example _ -> (
            let written =
              if a.site t.path = None then text t.loc
              else if t.loc.file <> file then ""
              else
                match List.find_opt (fun (x : Sexp.t) -> x.path = t.path && x.span = t.loc) a.expanded with
                | Some form ->
                    let rec unmark (x : Sexp.t) : Sexp.t =
                      { x with mark = None; node = (match x.node with List (b, l) -> List (b, List.map unmark l) | n -> n) }
                    in
                    Fmt.format { Reader.tops = [ { Sexp.form = unmark form; broken = false } ]; diags = [] }
                | None -> ""
            in
            let x = example_expr written in
            if x = "" then acc
            else
              match acc with
              | (off, (i : item)) :: rest -> (off, { i with examples = i.examples @ [ x ] }) :: rest
              | [] -> leading := !leading @ [ x ]; [])
        | Fn { name; attrs; _ } when List.mem Ast.Lemma attrs ->
            at { name = name.name; kind = "lemma"; ty = Option.value (scheme_of name.name) ~default:""; examples = [] } :: acc
        | Fn { name; _ } | Val { name; _ } | Measure { name; _ } ->
            at { name = name.name; kind = "val"; ty = Option.value (scheme_of name.name) ~default:""; examples = [] } :: acc
        | Type ds ->
            List.rev_map
              (fun (d : Ast.tydecl) ->
                at { name = d.tname.name; kind = "type"; ty = type_text d.tname.name d.tparams (Some (tydef_text d.tdef));
                     examples = [] })
              ds
            @ acc
        | Module { name; _ } -> List.rev (mod_item t.loc.start.off "module" name) @ acc
        | Functor { name; _ } -> List.rev (mod_item t.loc.start.off "functor" name) @ acc
        | Sig { name; _ } -> List.rev (mod_item t.loc.start.off "sig" name) @ acc
        | _ -> acc)
      [] a.core
    |> List.rev
  in
  let macros =
    List.filter_map
      (fun (m : Macro.t) ->
        if List.length m.def_path = 1 then Some (m.def_span.start.off, { name = m.name; kind = "macro"; ty = m.usage; examples = [ m.usage ] })
        else None)
      a.macros
  in
  let all = List.map snd (List.stable_sort (fun (x, _) (y, _) -> compare x y) (defs @ macros)) in
  !leading,
  match (f.file_sig, a.core) with
  | Some sg, { t = Sig { items; _ }; _ } :: _ ->
      let find kind n = List.find_opt (fun i -> i.kind = kind && i.name = n) all in
      List.filter_map
        (function
          | Ast.SVal (id, _, _, _) ->
              let ty =
                List.find_map (function Tast.SigVal (n, s, _) when n = id.name -> Some (Ty.to_string s.body) | _ -> None) sg
              in
              Some { name = id.name; kind = "val"; ty = Option.value ty ~default:"";
                     examples = (match find "val" id.name with Some i -> i.examples | None -> []) }
          | SType (id, params, def, _) ->
              Some { name = id.name; kind = "type"; ty = type_text id.name params (Option.map tydef_text def);
                     examples = (match find "type" id.name with Some i -> i.examples | None -> []) }
          | SMacro id -> find "macro" id.name
          | SMeasure (id, _, _) ->
              let ty = List.find_map (function Tast.SigMeasure (n, s, _, _) when n = id.name -> Some (Ty.to_string s.body) | _ -> None) sg in
              Some { name = id.name; kind = "measure"; ty = Option.value ty ~default:""; examples = [] }
          | SLemma (id, _) ->
              let ty = List.find_map (function Tast.SigVal (n, s, _) when n = id.name -> Some (Ty.to_string s.body) | _ -> None) sg in
              Some { name = id.name; kind = "lemma"; ty = Option.value ty ~default:""; examples = [] }
          | SInvariant _ -> None)
        items
  | _ -> all

(* a prelude val's type as declared. [w] is the type as written in the .nli, [t] the inferred one, walked
   together: a refinement prints as {v : T | P}, T being [t]'s text there; (sendable T) prints as
   written; an unlabelled argument written with a name prints as (x : T); a type variable prints with its
   .nli name, and a variable the .nli does not name takes a name that is neither a written variable nor
   an argument or refinement binder; every other position prints as Ty prints it (qualified names,
   labels), through one printer so type variables keep one name. *)
let refined_text (w : Ast.ty) (t : Ty.t) =
  (* at most [n] arguments: a result written as an alias of an arrow ((-> .. handler)) stays the result *)
  let flat n ta =
    let rec go k acc t = match Ty.repr t with Ty.TArrow (l, a, r) when k > 0 -> go (k - 1) ((l, a) :: acc) r | r -> (List.rev acc, r) in
    go n [] ta
  in
  let seeds = ref [] and reserved = ref [] in
  let reserve n = if not (List.mem n !reserved) then reserved := n :: !reserved in
  let rec collect (w : Ast.ty) (t : Ty.t) =
    match (w, Ty.repr t) with
    | TVar n, Ty.TVar r -> if not (List.mem_assq r !seeds) then seeds := (r, n) :: !seeds
    | TRefine (v, b, _), _ -> reserve v; collect b t
    | TSendable b, _ -> collect b t
    | TArrow (args, r), (Ty.TArrow _ as ta) ->
        List.iter (fun (n, _) -> Option.iter reserve (Ast.arg_name n)) args;
        let targs, tr = flat (List.length args) ta in
        if List.length targs = List.length args then (
          List.iter2 (fun (_, wa) (_, a) -> collect wa a) args targs;
          collect r tr)
    | TName (_, _, wargs), Ty.TCon (_, targs) when List.length wargs = List.length targs -> List.iter2 collect wargs targs
    | TTuple ws, Ty.TTuple ts when List.length ws = List.length ts -> List.iter2 collect ws ts
    | TResult (x, RowType e), Ty.TCon (_, [ a; b ]) -> collect x a; collect e b
    | TResult (x, Row _), Ty.TCon (_, [ a; _ ]) -> collect x a
    | _ -> ()
  in
  collect w t;
  let pr = Ty.printer ~names:(!seeds @ List.map (fun n -> (ref (Ty.Unbound (-1, 0)), n)) !reserved) () in
  let rec go (w : Ast.ty) (t : Ty.t) =
    match (w, Ty.repr t) with
    | TRefine (v, b, p), _ -> "{" ^ v ^ " : " ^ go b t ^ " | " ^ Sexp.to_string p ^ "}"
    | TSendable b, _ -> "(sendable " ^ go b t ^ ")"
    | TArrow (args, r), (Ty.TArrow _ as ta) ->
        let targs, tr = flat (List.length args) ta in
        if List.length targs <> List.length args then pr t
        else
          (* arguments before the result: the printer names unnamed type variables in the order it meets them *)
          let ps =
            String.concat ""
              (List.map2
                 (fun (wn, wa) (l, a) ->
                   " "
                   ^
                   match (l, wn) with
                   | Ty.Nolabel, Some n -> "(" ^ n ^ " : " ^ go wa a ^ ")"
                   | Ty.Nolabel, None -> go wa a
                   | l, _ -> "(" ^ Ty.lbl_text l ^ " : " ^ go wa a ^ ")")
                 args targs)
          in
          let res = go r tr in
          "(->" ^ ps ^ " " ^ res ^ ")"
    (* an alias the checker expanded: its written name. An .nli writes a lowercase name of its own module's type as a
       type variable ((option cents), cents a refined alias of int to Ty), a qualified or applied one as a name *)
    | TVar n, tt when (match tt with Ty.TVar _ -> false | Ty.TCon (p, _) -> p.name <> n | _ -> true) -> n
    | TName (_, n, _), tt when (match tt with Ty.TCon (p, _) -> p.name <> n | _ -> true) -> Ast.ty_text w
    | TName (_, _, wargs), Ty.TCon (p, targs) when wargs <> [] && List.length wargs = List.length targs ->
        "(" ^ Ty.path_to_string p ^ String.concat "" (List.map2 (fun wa a -> " " ^ go wa a) wargs targs) ^ ")"
    | TTuple ws, Ty.TTuple ts when List.length ws = List.length ts ->
        "(tuple" ^ String.concat "" (List.map2 (fun wa a -> " " ^ go wa a) ws ts) ^ ")"
    | TResult (x, RowType e), Ty.TCon (p, [ a; b ]) -> "(" ^ Ty.path_to_string p ^ " " ^ go x a ^ " " ^ go e b ^ ")"
    | TResult (x, Row _), Ty.TCon (p, [ a; b ]) -> "(" ^ Ty.path_to_string p ^ " " ^ go x a ^ " " ^ pr b ^ ")"
    | _ -> pr t
  in
  go w t

(* a prelude variant's constructors with their argument types, (| (Missing string) ..), a constructor's
   type parameters printed with the type's own parameter names *)
let variant_text (m : Env.modenv) params cs =
  let ctor c =
    match Hashtbl.find_opt m.ctors c with
    | Some (ci : Env.ctor_info) when ci.cargs <> [] ->
        let sub =
          if List.length ci.cparams = List.length params then
            List.map2 (fun id n -> (id, Ty.TCon ({ Ty.modpath = []; name = n }, []))) ci.cparams params
          else []
        in
        let pr = Ty.printer () in
        "(" ^ c ^ String.concat "" (List.map (fun a -> " " ^ pr (Ty.subst sub a)) ci.cargs) ^ ")"
    | _ -> c
  in
  "(|" ^ String.concat "" (List.map (fun c -> " " ^ ctor c) cs) ^ ")"

(* A prelude module's items in definition order, each with its .nli examples (a name that is a type and
   a value: on the value). *)
let rec prelude_items name =
  (* a dotted name is a submodule path, Eio.Path *)
  let m =
    match
      List.fold_left
        (fun acc seg -> match acc with Some (m : Env.modenv) -> Hashtbl.find_opt m.modules seg | None -> None)
        (Some (Env.prelude ())) (String.split_on_char '.' name)
    with
    | Some m -> m
    | None -> usage "%s is neither a file nor a prelude module" name
  in
  let seen = Hashtbl.create 16 in
  List.concat_map
    (fun n ->
      if Hashtbl.mem seen n then []
      else (
        Hashtbl.replace seen n ();
        (match Hashtbl.find_opt m.types n with
        | Some (d : Env.tydecl) ->
            (* the .nli's own parameter names; an alias as written (a refined alias keeps its
               refinement) *)
            let written = Hashtbl.find_opt Env.nli_type_decls d.tpath in
            let params =
              match written with
              | Some (ps, _) when List.length ps = List.length d.tparams -> ps
              | _ -> List.map Ty.var_name d.tparams
            in
            let ty =
              match (d.tdef, written) with
              | `Alias _, Some (_, Some (Ast.Alias _ as def)) -> type_text n params (Some (tydef_text def))
              | `Alias t, _ -> type_text n params (Some (Ty.to_string t))
              | `Variant cs, _ -> type_text n params (Some (variant_text m params cs))
              | _ -> type_text n params None
            in
            let examples = if Hashtbl.mem m.values n then [] else prelude_examples_of (name ^ "." ^ n) in
            [ { name = n; kind = "type"; ty; examples } ]
        | None -> [])
        @ (match Hashtbl.find_opt m.values n with
          | Some (v : Env.value_info) ->
              let ty = match v.wty with Some w -> refined_text w v.scheme.body | None -> Ty.to_string v.scheme.body in
              [ { name = n; kind = "val"; ty; examples = prelude_examples_of (name ^ "." ^ n) } ]
          | None -> [])
        @ (match Hashtbl.find_opt m.modules n with
          | Some _ -> [ { name = n; kind = "module"; ty = prelude_sig_text (name ^ "." ^ n); examples = [] } ]
          | None -> [])))
    (m.order @ List.sort compare (List.filter (fun n -> not (List.mem n m.order)) (Hashtbl.fold (fun n _ acc -> n :: acc) m.modules [])))

(* a prelude submodule's one-line signature, (sig (val f : T) (type t) ..), its own submodules as (module M) *)
and prelude_sig_text name =
  sig_text
    (List.map
       (fun i -> match i.kind with "val" -> "(val " ^ i.name ^ " : " ^ i.ty ^ ")" | "module" -> "(module " ^ i.name ^ ")" | _ -> i.ty)
       (prelude_items name))

let sig_of (opts : Driver.opts) target =
  let t0 = Unix.gettimeofday () in
  let result module_name (mod_examples, items) =
    let json =
      `Assoc
        [ ("module", `String module_name);
          ("examples", `List (List.map (fun x -> `String x) mod_examples));
          ( "items",
            `List
              (List.map
                 (fun i ->
                   `Assoc
                     [ ("name", `String i.name); ("kind", `String i.kind); ("type", `String i.ty);
                       ("examples", `List (List.map (fun x -> `String x) i.examples)) ])
                 items) ) ]
    in
    let first i = match i.examples with x :: _ when x <> i.ty -> "\t" ^ one_line x | _ -> "" in
    (json, fun () -> List.iter (fun i -> Out.printf "%s %s : %s%s\n" i.kind i.name i.ty (first i)) items)
  in
  if Source.exists target then
    let src = Driver.read_bytes target in
    let a = Driver.analyse ~strict:opts.strict ~target:opts.target ~file:target src in
    match a.tast with
    | None -> fail ~trust:a.trust ~contracts:a.contracts opts ~t0 a.diags
    | Some f ->
        let json, text = result f.module_name (file_items ~file:target ~src a f) in
        print_result ~trust:a.trust ~contracts:a.contracts opts ~t0 a.diags json text;
        0
  else
    let json, text = result target (prelude_examples_of target, prelude_items target) in
    print_result opts ~t0 [] json text;
    0

(* ---------- nl examples (05 §4) ---------- *)

type example = { ex_name : string; ex_path : string; topics : string list; source : string }

(* DIR/index.tsv: an optional header row (first cell "file"), then file<TAB>topics<TAB>source<TAB>license<TAB>date,
   topics comma-separated (05 §4). Only the files it lists are examples; a row whose file is missing, is not a .nl
   file, or names a path (a "/" in it) is skipped. *)
let sidecar ~root dir =
  let idx = Filename.concat (Filename.concat root dir) "index.tsv" in
  if not (Source.exists idx) then []
  else
    let rows = String.split_on_char '\n' (Driver.read_bytes idx) in
    let rows = match rows with h :: rest when String.starts_with ~prefix:"file\t" h || h = "file" -> rest | rows -> rows in
    List.filter_map
      (fun row ->
        match String.split_on_char '\t' row with
        | file :: topics :: _ when file <> "" && not (String.contains file '/') ->
            let rel = dir ^ "/" ^ file in
            let p = Filename.concat root rel in
            if Filename.check_suffix file ".nl" && Source.exists p && not (Source.is_directory p) then
              Some
                { ex_name = Filename.remove_extension file; ex_path = rel;
                  topics = List.filter (( <> ) "") (List.map String.trim (String.split_on_char ',' topics));
                  source = Driver.read_bytes p }
            else None
        | _ -> None)
      rows

let examples (opts : Driver.opts) ~topic ~root =
  let t0 = Unix.gettimeofday () in
  if not (Source.exists root && Source.is_directory root) then usage "%s: no such directory" root;
  let found =
    List.sort (fun a b -> String.compare a.ex_path b.ex_path) (sidecar ~root "examples")
    |> List.filter (fun e -> match topic with None -> true | Some t -> List.mem t e.topics)
  in
  let json =
    `Assoc
      [ ("topic", match topic with Some t -> `String t | None -> `Null);
        ( "examples",
          `List
            (List.map
               (fun e ->
                 `Assoc
                   [ ("name", `String e.ex_name); ("path", `String e.ex_path);
                     ("topics", `List (List.map (fun t -> `String t) e.topics));
                     ("source", `String e.source) ])
               found) ) ]
  in
  print_result opts ~t0 [] json (fun () -> List.iter (fun e -> Out.printf "%s \xe2\x80\x94 %s\n" e.ex_path (String.concat ", " e.topics)) found);
  0

(* ---------- nl vocab: derivers and prelude bindings (10 §3) ---------- *)

let deriver_generates = function
  | "show" -> [ "pp-T"; "show-T" ]
  | "eq" -> [ "equal-T" ]
  | "compare" -> [ "compare-T" ]
  | "hash" -> [ "hash-fold-T"; "hash-T" ]
  | "yojson" -> [ "T-to-yojson"; "T-of-yojson" ]
  | "sexp" -> [ "T-to-sexp"; "T-of-sexp" ]
  | "gen" -> [ "gen-T" ]
  | "of-req-json" -> [ "T-of-req-json" ]
  | "to-req-json" -> [ "T-to-req-json" ]
  | "route-params" -> [ "T-route-params" ]
  | "sql-params" -> [ "T-to-sql"; "T-sql-types" ]
  | "sql-row" -> [ "T-of-sql" ]
  | "sql-conflict" -> [ "T-of-sql" ]
  | n -> [ n ]

let derivers_json () =
  `List
    (List.map
       (fun (n, _) ->
         `Assoc
           [ ("name", `String n); ("examples", `List [ `String ("(derive " ^ n ^ ")") ]);
             ("generates", `List (List.map (fun g -> `String g) (deriver_generates n))) ])
       Derive.all)

let rec module_bindings prefix (m : Env.modenv) =
  let vals = Hashtbl.fold (fun n (v : Env.value_info) acc -> (prefix ^ n, Ty.to_string v.scheme.body) :: acc) m.values [] in
  vals @ submodule_bindings prefix m

and submodule_bindings prefix (m : Env.modenv) =
  Hashtbl.fold (fun n sub acc -> module_bindings (prefix ^ n ^ ".") sub @ acc) m.modules []

let bindings () = List.sort_uniq compare (submodule_bindings "" (Env.prelude ()))

let bindings_json () =
  `List
    (List.map
       (fun (n, ty) ->
         `Assoc
           [ ("name", `String n); ("type", `String ty);
             ("examples", `List (List.map (fun x -> `String x) (prelude_examples_of n))) ])
       (bindings ()))

(* ---------- nl audit --partial (04 §2 rule 3) ---------- *)

(* Analyse like [nl check]: any error prints its diagnostics and exits 1. Otherwise one line per
   [(partial "reason")] fn, then one per called interop [(partial)] item, each with its transitive
   callers in the file's call graph; nothing else is printed. *)
let audit_partial (opts : Driver.opts) files =
  let t0 = Unix.gettimeofday () in
  let analyses = List.map (fun file -> Driver.analyse ~strict:opts.strict ~target:opts.target ~file (Driver.read_bytes file)) files in
  let diags = List.concat_map (fun (a : Driver.analysis) -> a.diags) analyses in
  if List.exists Diag.is_error diags || List.exists (fun (a : Driver.analysis) -> a.tast = None) analyses then
    fail ~trust:(List.fold_left (fun t (a : Driver.analysis) -> Diag.add_trust t a.trust) Diag.no_trust analyses)
      ~contracts:(List.fold_left (fun c (a : Driver.analysis) -> Contracts.add c a.contracts) Contracts.zero analyses) opts ~t0 diags
  else begin
    List.iter
      (fun (a : Driver.analysis) ->
        let tast = Option.get a.tast in
        let g = Total.call_graph tast in
        let entry fn (sp : Loc.span) path reason =
          (fn, sp, path, reason, Total.callers g fn)
        in
        let items =
          List.map (fun (fn, sp, path, r) -> entry fn sp path r) (Total.partials a.core)
          @ List.map (fun (fn, sp, path) -> entry fn sp path "interop signature") (Total.interop_partials tast)
        in
        List.iter
          (fun (fn, (sp : Loc.span), path, reason, cs) ->
            match opts.format with
            | Json ->
                Out.print_endline
                  (Yojson.Safe.to_string
                     (`Assoc
                       [ ("audit", `String "partial"); ("fn", `String fn);
                         ("span", Diag.span_json (Diag.info sp path)); ("reason", `String reason);
                         ("transitive_callers", `List (List.map (fun c -> `String c) cs)) ]))
            | Text ->
                Out.printf "%s (%d:%d) %s <- %s\n" fn sp.start.line sp.start.col
                  (if reason = "interop signature" then "interop" else Printf.sprintf "%S" reason)
                  (if cs = [] then "(none)" else String.concat ", " cs))
          items)
      analyses;
    0
  end

(* ---------- nl audit --refine ---------- *)

type refine_entry = { kind : string; span : Loc.span; path : int list; text : string }

(* The file through the refinement checker (always on here, with the run's budget and cache): any
   error but a budget exhaustion is [Error] with the file's diagnostics. Otherwise, in span order,
   one entry per [(assume p)] site (its source text), per distinct refined .nli item used (its first
   use, its signature) and per [refine/timeout] obligation (its origin). With the file's trust surface. *)
let refine_audit_file (opts : Driver.opts) file : (refine_entry list, Diag.t list) result * Diag.trust =
  let src = Driver.read_bytes file in
  let a = Driver.analyse ~strict:opts.strict ~target:opts.target ~refine:true ~cache:opts.cache ?budget:opts.budget ~file src in
  ( (
  let timeout (d : Diag.t) = d.code = "refine/timeout" in
  if List.exists (fun d -> Diag.is_error d && not (timeout d)) a.diags then Error a.diags
  else
    (* a timeout is an error, so the typed tree is the checker-free analysis's *)
    let tast = match a.tast with Some f -> Some f | None -> (Driver.analyse ~strict:opts.strict ~target:opts.target ~file src).tast in
    match tast with
    | None -> Error a.diags
    | Some f ->
        let slice (sp : Loc.span) =
          try String.sub src sp.start.off (sp.stop.off - sp.start.off) with Invalid_argument _ -> "(assume ...)"
        in
        let signature n =
          match List.find_opt (fun (r : Env.refined) -> r.rname = n) (Boundary.refined f) with
          | Some r -> Printf.sprintf "(val %s : %s)" n (ast_ty r.rty)
          | None -> n
        in
        let origin (d : Diag.t) =
          match d.obligation with
          | Some (`Assoc l) -> ( match List.assoc_opt "origin" l with Some (`String o) -> o | _ -> d.message)
          | _ -> d.message
        in
        let entries =
          List.map (fun (span, path) -> { kind = "assume"; span; path; text = slice span }) (Trust.assumes f)
          @ List.map (fun (n, span, path) -> { kind = "nli"; span; path; text = signature n }) (Trust.nli_uses f)
          @ List.map
              (fun (n, (vi : Env.value_info), span, path) ->
                let ty = match vi.wty with Some t -> ast_ty t | None -> Ty.to_string vi.scheme.body in
                { kind = "nli"; span; path; text = Printf.sprintf "(val %s : %s (pure))" n ty })
              (Trust.nli_pure_uses f)
          @ List.map
              (fun (_, name, file, span, path) -> { kind = "lemma"; span; path; text = Printf.sprintf "lemma `%s` from `%s`" name file })
              (Trust.nli_lemmas f)
          @ List.filter_map
              (fun (d : Diag.t) ->
                if timeout d then Some { kind = "timeout"; span = d.primary.span; path = d.primary.path; text = origin d } else None)
              a.diags
        in
        let key e = (e.span.start.off, e.span.stop.off) in
        Ok (List.stable_sort (fun a b -> compare (key a) (key b)) entries) ),
    a.trust )

let refine_entries opts file = fst (refine_audit_file opts file)

(* Like [nl audit --partial]: any error (but a budget exhaustion) prints its diagnostics and exits
   1; otherwise only the audit lines, exit 0. *)
let audit_refine (opts : Driver.opts) files =
  let t0 = Unix.gettimeofday () in
  let runs = List.map (refine_audit_file opts) files in
  let results = List.map fst runs in
  let trust = List.fold_left (fun t (_, t') -> Diag.add_trust t t') Diag.no_trust runs in
  let errors = List.concat_map (function Error ds -> ds | Ok _ -> []) results in
  if errors <> [] then fail ~trust opts ~t0 (Diag.sort errors)
  else begin
    List.iter
      (function
        | Error _ -> ()
        | Ok es ->
            List.iter
              (fun e ->
                match opts.format with
                | Json ->
                    Out.print_endline
                      (Yojson.Safe.to_string
                         (`Assoc
                           [ ("audit", `String "refine"); ("kind", `String e.kind);
                             ("span", Diag.span_json (Diag.info e.span e.path)); ("text", `String e.text) ]))
                | Text -> Out.printf "%s (%d:%d) %s\n" e.kind e.span.start.line e.span.start.col e.text)
              es)
      results;
    0
  end

(* ---------- nl audit --parallel ---------- *)

(* Like [nl audit --partial]: any error prints [nl check]'s diagnostics and exits 1; otherwise one
   line per unsafe_sendable site and per sendable (audit ..) item of an imported .nli
   ([Send.audit_entries]), sorted by file then offset, exit 0. *)
let audit_parallel (opts : Driver.opts) files =
  let t0 = Unix.gettimeofday () in
  let analyses = List.map (fun file -> Driver.analyse ~strict:opts.strict ~target:opts.target ~file (Driver.read_bytes file)) files in
  let diags = List.concat_map (fun (a : Driver.analysis) -> a.diags) analyses in
  if List.exists Diag.is_error diags || List.exists (fun (a : Driver.analysis) -> a.tast = None) analyses then
    fail ~trust:(List.fold_left (fun t (a : Driver.analysis) -> Diag.add_trust t a.trust) Diag.no_trust analyses)
      ~contracts:(List.fold_left (fun c (a : Driver.analysis) -> Contracts.add c a.contracts) Contracts.zero analyses) opts ~t0 diags
  else begin
    let entries = List.concat_map (fun (a : Driver.analysis) -> Send.audit_entries (Option.get a.tast)) analyses in
    let key (e : Send.audit_entry) = (e.span.file, e.span.start.off, e.span.stop.off) in
    (* each file lists its own imports: an .nli imported by two files is listed once *)
    let entries = List.sort_uniq (fun a b -> compare (key a, a.kind, a.ty) (key b, b.kind, b.ty)) entries in
    List.iter
      (fun (e : Send.audit_entry) ->
        let kind = match e.kind with `Unsafe -> "unsafe_sendable" | `Audit -> "audit" in
        match opts.format with
        | Json ->
            Out.print_endline
              (Yojson.Safe.to_string
                 (`Assoc
                   [ ("audit", `String "parallel"); ("kind", `String kind); ("span", Diag.span_json (Diag.info e.span e.path));
                     ("type", `String e.ty); ("reason", `String e.reason) ]))
        | Text -> (
            match e.kind with
            | `Unsafe ->
                (* several files: the site names its file *)
                let file = match files with [ _ ] -> "" | _ -> e.span.file ^ ": " in
                Out.printf "%sunsafe_sendable (%d:%d) %s %S\n" file e.span.start.line e.span.start.col e.ty e.reason
            | `Audit -> Out.printf "audit %s:%d:%d %s %S\n" e.span.file e.span.start.line e.span.start.col e.ty e.reason))
      entries;
    0
  end

(* ---------- nl audit --provenance ---------- *)

(* Like [nl audit --parallel]: any error prints [nl check]'s diagnostics and exits 1; otherwise one
   line per [Trust.provenance_sites] site of each file in source order: kind, file, line, col, item
   and, for an audited .nli item, its reason. Exit 0. *)
let audit_provenance (opts : Driver.opts) files =
  let t0 = Unix.gettimeofday () in
  let analyses = List.map (fun file -> Driver.analyse ~strict:opts.strict ~target:opts.target ~file (Driver.read_bytes file)) files in
  let diags = List.concat_map (fun (a : Driver.analysis) -> a.diags) analyses in
  if List.exists Diag.is_error diags || List.exists (fun (a : Driver.analysis) -> a.tast = None) analyses then
    fail ~trust:(List.fold_left (fun t (a : Driver.analysis) -> Diag.add_trust t a.trust) Diag.no_trust analyses)
      ~contracts:(List.fold_left (fun c (a : Driver.analysis) -> Contracts.add c a.contracts) Contracts.zero analyses) opts ~t0 diags
  else begin
    List.iter
      (fun (a : Driver.analysis) ->
        List.iter
          (fun (kind, (sp : Loc.span), _, item, reason) ->
            match opts.format with
            | Json ->
                Out.print_endline
                  (Yojson.Safe.to_string
                     (`Assoc
                       ([ ("kind", `String kind); ("file", `String sp.file); ("line", `Int sp.start.line); ("col", `Int sp.start.col);
                          ("item", `String item) ]
                       @ match reason with Some r -> [ ("reason", `String r) ] | None -> [])))
            | Text ->
                Out.printf "%s %s:%d:%d %s%s\n" kind sp.file sp.start.line sp.start.col item
                  (match reason with Some r -> Printf.sprintf " %S" r | None -> ""))
          (Trust.provenance_sites (Option.get a.tast)))
      analyses;
    0
  end

(* ---------- nl audit --catch ---------- *)

(* an Eio sub-pattern without its [as e] binding: [(Eio.Io (..) as e)] -> [Eio.Io (..)] *)
let eio_pattern p =
  let n = String.length p and suffix = " as e)" in
  let m = String.length suffix in
  if n > m + 1 && p.[0] = '(' && String.sub p (n - m) m = suffix then String.sub p 1 (n - m - 1) else p

(* Like [nl audit --provenance]: any error prints [nl check]'s diagnostics and exits 1; otherwise one
   line per item of the imported user .nli files carrying a (catch ..) kind ([Trust.catch_items]), used
   or not, sorted by .nli file then item, each once: its kind ([row], [option] for (catch), [string] for
   (catch string)), the row's tags sorted and, aligned with them, the OCaml exception each matches (a
   path tag's path as written; a table tag's [exn], or for an Eio sub-pattern its pattern without the
   [as e] binding); both [] for the [option] and [string] kinds. Exit 0. *)
let audit_catch (opts : Driver.opts) files =
  let t0 = Unix.gettimeofday () in
  let analyses = List.map (fun file -> Driver.analyse ~strict:opts.strict ~target:opts.target ~file (Driver.read_bytes file)) files in
  let diags = List.concat_map (fun (a : Driver.analysis) -> a.diags) analyses in
  if List.exists Diag.is_error diags || List.exists (fun (a : Driver.analysis) -> a.tast = None) analyses then
    fail ~trust:(List.fold_left (fun t (a : Driver.analysis) -> Diag.add_trust t a.trust) Diag.no_trust analyses)
      ~contracts:(List.fold_left (fun c (a : Driver.analysis) -> Contracts.add c a.contracts) Contracts.zero analyses) opts ~t0 diags
  else begin
    let row (nli, item, (k : Nli.catch_kind)) =
      let kind, tags, exns =
        match k with
        | `Opt -> ("option", [], [])
        | `Str -> ("string", [], [])
        | `Row specs ->
            (* a clean check refused every unknown tag (catch_check), so [find] failing is a bug *)
            let exn (tag, path, _) =
              match path with
              | Some p -> p
              | None -> (
                  match Catch_table.find tag with
                  | Some { Catch_table.eio_sub = true; pattern; _ } -> eio_pattern pattern
                  | Some e -> e.Catch_table.exn
                  | None -> invalid_arg ("audit_catch: unknown tag " ^ tag))
            in
            let specs = List.sort (fun (a, _, _) (b, _, _) -> compare a b) specs in
            ("row", List.map (fun (t, _, _) -> t) specs, List.map exn specs)
      in
      (nli, item, kind, tags, exns)
    in
    (* each file lists its own imports: an .nli imported by two files is listed once *)
    let rows =
      List.sort_uniq compare (List.concat_map (fun (a : Driver.analysis) -> List.map row (Trust.catch_items (Option.get a.tast))) analyses)
    in
    let strs l = `List (List.map (fun s -> `String s) l) in
    List.iter
      (fun (nli, item, kind, tags, exns) ->
        match opts.format with
        | Json ->
            Out.print_endline
              (Yojson.Safe.to_string
                 (`Assoc
                   [ ("audit", `String "catch"); ("nli", `String nli); ("item", `String item); ("kind", `String kind); ("tags", strs tags);
                     ("exceptions", strs exns) ]))
        | Text ->
            Out.printf "%s %s %s%s\n" kind nli item (String.concat "" (List.map2 (fun t e -> " " ^ t ^ "=" ^ e) tags exns)))
      rows;
    0
  end

(* nl audit --sql, one line per policy escape: the (sql-unchecked ..) vals and the imported
   policies' global-read and link clauses ({!Trust.sql_items}); an escape of an .nli imported by two files is
   listed once. Also one [built] line per built query, at its (query ..) form, and one line per hand literal not
   escaped by (sql-unchecked access ..). The audit lists; it never refuses a file because a hand literal's proof
   fails. The refusal is decided on the analysis with no solver (a file nl check --no-refine rejects prints its
   diagnostics and exits 1); a second analysis with z3 (the policy phase under refine, as nl check runs it) then
   classifies each hand literal: [hand-text] when the text checker proved it, else [hand-unproved] with its sql/*
   codes, or [hand-unproved .. no solver ran (..)] when z3 is missing or the refine option is off (--no-refine). *)
let audit_sql (opts : Driver.opts) files =
  let t0 = Unix.gettimeofday () in
  let analyses =
    List.map (fun file -> let src = Driver.read_bytes file in (file, src, Driver.analyse ~strict:opts.strict ~refine:false ~target:opts.target ~file src)) files
  in
  (* the second analysis, with z3, once per file: the hand literals' and the built queries'
     verdicts *)
  let refined = Hashtbl.create 4 in
  let refine_of file src =
    match Hashtbl.find_opt refined file with
    | Some r -> r
    | None ->
        let r =
          if not opts.refine then `Off "refine off"
          else
            let r = Driver.analyse ~strict:opts.strict ~refine:true ~target:opts.target ~file src in
            if List.exists (fun d -> Diag.code d = "refine/solver-missing") r.diags then `Off "z3 not found on PATH" else `Ran r.diags
        in
        Hashtbl.add refined file r;
        r
  in
  let rec prefix a b = match (a, b) with [], _ -> true | x :: a, y :: b -> x = y && prefix a b | _ -> false in
  (* a built query with an error at its (query ..) form in the analysis with z3 (the second check's
     internal/ice, a write-set refusal) is [built-failed] with the refusals' codes; it is listed, never refused *)
  let built_row file src (b : Sql_build_expand.built) =
    let failed =
      match refine_of file src with
      | `Off _ -> []
      | `Ran ds ->
          List.sort_uniq compare
            (List.concat_map
               (fun (d : Diag.t) ->
                 if not (Diag.is_error d && prefix (snd b.at) d.primary.path) then []
                 else if d.code = "internal/ice" then
                   match List.filter_map (fun (_, n) -> match String.index_opt n ':' with Some i -> Some (String.sub n 0 i) | None -> None) d.secondary with
                   | [] -> [ d.code ]
                   | cs -> cs
                 else [ d.code ])
               ds)
    in
    match failed with
    | [] -> (fst b.at, "built", Sql_build_expand.summary b)
    | cs -> (fst b.at, "built-failed", Printf.sprintf "built-failed %s %s: %s" b.policy b.name (String.concat ", " cs))
  in
  let built_of (file, src, _) = List.map (built_row file src) (Sql_build_expand.built_queries ~file (Reader.read_string ~file src).tops) in
  let plain = List.map (fun (_, _, a) -> a) analyses in
  let diags = List.concat_map (fun (a : Driver.analysis) -> a.diags) plain in
  if List.exists Diag.is_error diags || List.exists (fun (a : Driver.analysis) -> a.tast = None) plain then
    fail ~trust:(List.fold_left (fun t (a : Driver.analysis) -> Diag.add_trust t a.trust) Diag.no_trust plain)
      ~contracts:(List.fold_left (fun c (a : Driver.analysis) -> Contracts.add c a.contracts) Contracts.zero plain) opts ~t0 diags
  else begin
    let site (s : Loc.span) = Printf.sprintf "%s:%d:%d" (Source.lexical s.file) s.start.line s.start.col in
    let hand (file, src, (a : Driver.analysis)) =
      let f = Option.get a.tast in
      if Trust.sql_hand_verdicts ~site:a.site f [] = [] then []
      else
        let pname = match Sql_policy.file_policy f with Some (p, _) -> p.name | None -> "?" in
        let verdict =
          let unsolved why _ = Some (Printf.sprintf "no solver ran (%s)" why) in
          match refine_of file src with
          | `Off why -> unsolved why
          | `Ran rdiags ->
              let v = Trust.sql_hand_verdicts ~site:a.site f rdiags in
              fun p ->
                match List.find_opt (fun (_, q, _) -> q = p) v with
                | Some (_, _, []) -> None
                | Some (_, _, codes) -> Some (String.concat ", " codes)
                | None -> Some "not listed"
        in
        (* the hand sites not escaped by (sql-unchecked access ..): those are listed as [unchecked] *)
        let hand_paths = List.map (fun (_, p, _) -> p) (Trust.sql_hand_verdicts ~site:a.site f []) in
        List.filter_map
          (fun (path, _, (lit : Tast.expr), _) ->
            if not (List.mem lit.path hand_paths) then None
            else
              let name = match path with [] -> "(a test)" | _ -> String.concat "." path in
              match verdict lit.path with
              | None -> Some (site lit.loc, "hand-text", Printf.sprintf "hand-text %s %s" pname name)
              | Some why -> Some (site lit.loc, "hand-unproved", Printf.sprintf "hand-unproved %s %s: %s" pname name why))
          (Sql_policy.effects f)
    in
    let rows =
      List.sort_uniq compare
        (List.concat_map (fun (a : Driver.analysis) -> List.map (fun (k, s, t) -> (site s, k, t)) (Trust.sql_listed (Option.get a.tast))) plain
        @ List.map (fun (s, k, t) -> (site s, k, t)) (List.concat_map built_of analyses)
        @ List.concat_map hand analyses)
    in
    List.iter
      (fun (s, k, t) ->
        match opts.format with
        | Json -> Out.print_endline (Yojson.Safe.to_string (`Assoc [ ("audit", `String "sql"); ("kind", `String k); ("span", `String s); ("text", `String t) ]))
        | Text -> Out.printf "%s %s %s\n" k s t)
      rows;
    0
  end

(* ---------- nl type --node: the refinement (10 §3) ---------- *)

let node_refinement ?target ~file src path =
  let a = Driver.analyse ?target ~file src in
  match a.tast with
  | Some f -> Refine.refinement_at ~measures:(Ast.measure_names a.core) ~src ?target Refine.default_opts f path
  | None -> None

(* ---------- nl fmt, nl vocab, nl expand ---------- *)

let write_file path s = Out_channel.with_open_bin path (fun oc -> output_string oc s)

let unified_diff path a b =
  let tmp s = let f = Filename.temp_file "nl" ".nl" in write_file f s; f in
  let fa = tmp a in
  let fb = try tmp b with e -> Sys.remove fa; raise e in
  Fun.protect
    ~finally:(fun () -> Sys.remove fa; Sys.remove fb)
    (fun () ->
      let ic = Unix.open_process_args_in "diff"
          [| "diff"; "-u"; "--label"; "a/" ^ path; "--label"; "b/" ^ path; fa; fb |] in
      let out = In_channel.input_all ic in
      ignore (Unix.close_process_in ic);
      out)

let fmt_files (opts : Driver.opts) ~check files =
  let t0 = Unix.gettimeofday () in
  let bad = ref [] and differ = ref false in
  List.iter
    (fun path ->
      let r = Reader.read_file path in
      if r.diags <> [] then bad := r.diags @ !bad
      else
        let src = Driver.read_bytes path and out = Fmt.format r in
        if out <> src then
          if check then (differ := true; Out.print_string (unified_diff path src out))
          else write_file path out)
    files;
  if !bad <> [] then (
    Driver.print_diags opts !bad ~elapsed_ms:(int_of_float ((Unix.gettimeofday () -. t0) *. 1000.));
    1)
  else if !differ then 1
  else 0

(* ---------- vocab ---------- *)

type entry = { name : string; usage : string; examples : string list }

let vocab_entries () =
  let macros = List.map (fun (m : Macro.t) -> { name = m.name; usage = m.usage; examples = [ m.usage ] }) (Expand.prelude ()) in
  let core = List.filter_map (fun n -> if n = "sql-queries" then None else Some { name = n; usage = "(core form)"; examples = [] }) Macro.core_forms in
  (* the policy item's clause heads, on the full page only (nl vocab --core omits them) *)
  let policy = List.map (fun (n, u) -> { name = n; usage = u; examples = [] }) Sql_policy_item.heads in
  (* sql-queries once, with its usage; its clause heads under it (the entry's examples), never on their own *)
  let built =
    match Sql_build.heads with
    | (n, u) :: clauses -> [ { name = n; usage = u; examples = List.map snd clauses } ]
    | [] -> []
  in
  List.sort (fun a b -> compare a.name b.name) (macros @ core @ policy @ built)

let vocab_json () =
  let e x =
    `Assoc [ ("name", `String x.name); ("shape", `String x.usage); ("examples", `List (List.map (fun s -> `String s) x.examples)) ]
  in
  `Assoc [ ("macros", `List (List.map e (vocab_entries ()))); ("derivers", derivers_json ()); ("bindings", bindings_json ()) ]

let vocab format ~core ~json =
  if core then Out.print_string Vocab_core.text
  else if json || format = Driver.Json then Out.print_endline (Yojson.Safe.to_string (vocab_json ()))
  else List.iter (fun x -> Out.printf "%s\t%s\n" x.name x.usage) (vocab_entries ());
  0

(* ---------- expand ---------- *)

(* source subtree at [path] (index 0 of a list is its head) *)
let rec subtree (sx : Sexp.t) = function
  | [] -> Some sx
  | i :: rest -> (
      match sx.node with
      | List (_, kids) when i >= 0 && i < List.length kids -> subtree (List.nth kids i) rest
      | _ -> None)

(* first node (pre-order) that is the result of expanding the macro use at source path [p] *)
let rec find_origin p (sx : Sexp.t) =
  match sx.origin with
  | Some (_, cp) when cp = p -> Some sx
  | _ -> ( match sx.node with List (_, l) -> List.find_map (find_origin p) l | Atom _ -> None)

let rec is_prefix p q = match (p, q) with [], _ -> true | x :: p', y :: q' -> x = y && is_prefix p' q' | _ -> false

let top_of form : Sexp.top = { form; broken = false }

(* one entry per derived type and deriver (pp-T and show-T are one show entry) *)
let dedup_derived (l : (int * string * string) list) =
  List.fold_left (fun acc (_, t, d) -> if List.mem (t, d) acc then acc else acc @ [ (t, d) ]) [] l

let derived_json (t, d) = `Assoc [ ("type", `String t); ("deriver", `String d) ]

let step_json (s : Expand.step) =
  `Assoc
    [ ("macro", `String s.macro); ("path", `List (List.map (fun i -> `Int i) s.path));
      ("clause", `Int s.clause); ("depth", `Int s.depth) ]

(* [--node PATH] is in SOURCE (pre-expansion) coordinates.
   - [i]: the top form [i]. The file is expanded once through form [i-1] and once through
     form [i]; the output tops that only the second run produced are the expansion of form [i]
     (zero for a defmacro, several for a splice).
   - [i; j; ...]: the input is the source subtree at that path; the output is the first node
     of the expanded top [i] that came from the macro use at that path. A path that is not a
     macro use has no expansion of its own and is an error (exit 2).
   Binders bound outside the printed subtree are not in scope for the mark-aware printer, so
   a marked reference to an outer binder prints bare there. *)
(* a prefix run's error (--node): shown as nl check would show it, never an empty success *)
exception Prefix_diags of Diag.t list

(* nl expand --sql-texts DIR writes each built literal's text as DIR/NAME.CASE.sql (the
   printer's text followed by one LF), making DIR when absent; a DIR holding any other
   file is refused before anything is written *)
let write_sql_texts (opts : Driver.opts) ~file tops dir =
  let texts =
    List.concat_map
      (fun (b : Sql_build_expand.built) ->
        List.map (fun (p : Sql_print_tsql.printed) -> (Printf.sprintf "%s.%s.sql" b.name (Sql_build_expand.case_file p.case), p.text ^ "\n")) b.printed)
      (Sql_build_expand.built_queries ~file tops)
  in
  if Sys.file_exists dir then begin
    if not (Sys.is_directory dir) then usage "--sql-texts %s: not a directory" dir;
    match List.filter (fun f -> not (List.mem_assoc f texts)) (List.sort compare (Array.to_list (Sys.readdir dir))) with
    | [] -> ()
    | f :: _ -> usage "--sql-texts %s: the directory holds %s, which is no text of %s" dir f file
  end
  else begin
    let rec mkdir_p d = if not (Sys.file_exists d) then (mkdir_p (Filename.dirname d); Sys.mkdir d 0o755) in
    mkdir_p dir
  end;
  let paths = List.map (fun (n, t) -> let p = Filename.concat dir n in Out_channel.with_open_bin p (fun oc -> output_string oc t); p) texts in
  (match opts.format with
  | Json -> Out.print_endline (Yojson.Safe.to_string (`Assoc [ ("sql_texts", `List (List.map (fun p -> `String p) paths)) ]))
  | Text -> List.iter Out.print_endline paths);
  0

let expand_file ?sql_texts (opts : Driver.opts) ~node ~depth ~raw ~step ~trace ~derive file =
  let t0 = Unix.gettimeofday () in
  let elapsed_ms () = int_of_float ((Unix.gettimeofday () -. t0) *. 1000.) in
  let r = Reader.read_file file in
  let module_name = Driver.module_name_of file in
  let limits =
    match depth with Some n -> { Expand.default_limits with max_depth = n } | None -> Expand.default_limits
  in
  (* a prefix of the file (--node) is expanded against the whole file's tops, so a sql-queries
     form resolves its policy as nl check does, wherever the import sits *)
  let run tops = Expand.expand_program ~limits ~stubs:(not derive) ~src_tops:r.tops ~file ~known_globals:[] ~module_name tops in
  let res = run r.tops in
  let diags = r.diags @ res.diags in
  let fail_with ds = Driver.print_diags opts ds ~elapsed_ms:(elapsed_ms ()); Driver.exit_code ds opts in
  if List.exists Diag.is_error diags then fail_with diags
  else match sql_texts with
  | Some dir -> List.iter (fun d -> prerr_endline (Diag.to_text d)) (Diag.sort diags); write_sql_texts opts ~file r.tops dir
  | None -> begin
    try (
    List.iter (fun d -> prerr_endline (Diag.to_text d)) (Diag.sort diags);
    let path = Option.map parse_path node in
    let n_tops = List.length r.tops in
    (* (path, input tops, output tops, steps, the derived functions) *)
    let path_l, in_tops, out_tops, steps, derived =
      match path with
      | None -> ([], r.tops, res.tops, res.steps, res.derived)
      | Some [] -> usage "empty --node path"
      | Some ([ i ] as p) ->
          if i < 0 || i >= n_tops then usage "--node %d: file has %d top-level forms" i n_tops;
          let upto k = run (List.filteri (fun j _ -> j < k) r.tops) in
          let before = upto i and through = upto (i + 1) in
          if List.exists Diag.is_error through.diags then raise (Prefix_diags through.diags);
          let out = List.filteri (fun j _ -> j >= List.length before.tops) through.tops in
          ( p, [ List.nth r.tops i ], out,
            List.filter (fun (s : Expand.step) -> List.hd s.path = i) through.steps,
            List.filter (fun (j, _, _) -> j >= List.length before.tops) through.derived )
      | Some (i :: _ as p) ->
          if i < 0 || i >= n_tops then usage "--node %d: file has %d top-level forms" i n_tops;
          let src = match subtree (List.nth r.tops i).form (List.tl p) with
            | Some s -> s | None -> usage "--node %s: no such node" (Option.get node) in
          let through = run (List.filteri (fun j _ -> j <= i) r.tops) in
          if List.exists Diag.is_error through.diags then raise (Prefix_diags through.diags);
          let out =
            match List.find_map (fun (t : Sexp.top) -> find_origin p t.form) through.tops with
            | Some o -> o
            | None -> usage "--node %s: no macro use at that path" (Option.get node)
          in
          (p, [ top_of src ], [ top_of out ],
           List.filter (fun (s : Expand.step) -> is_prefix p s.path) through.steps, [])
    in
    let steps_only =
      if step then
        match steps with
        | s :: _ -> Some s
        | [] -> usage "--step: no macro use to expand"
      else None
    in
    let path_l, in_tops, out_tops, steps =
      match steps_only with
      (* the step's own path (a query of sql-queries is below the top form) *)
      | Some s -> (s.path, [ top_of s.input ], [ top_of s.output ], [ s ])
      | None -> (path_l, in_tops, out_tops, steps)
    in
    let in_text =
      if path = None && not step then Fmt.format r
      else match Show.program in_tops with Ok t -> t | Error _ -> assert false (* only --raw can fail *)
    in
    match Show.program ~raw out_tops with
    | Error d -> fail_with [ d ]
    | Ok out_text ->
        (match opts.format with
        | Json ->
            Out.print_endline
              (Yojson.Safe.to_string
                 (`Assoc
                   [ ("path", `List (List.map (fun i -> `Int i) path_l)); ("input", `String in_text);
                     ("output", `String out_text); ("steps", `List (List.map step_json steps));
                     ("derived", `List (List.map derived_json (dedup_derived derived))) ]))
        | Text ->
            Out.print_string out_text;
            if trace then (
              Out.print_endline "--- trace ---";
              List.iter
                (fun (s : Expand.step) ->
                  let p = s.input.span.start in
                  Out.printf "%s:%d:%d %s %d %d\n" s.input.span.file p.line p.col s.macro s.clause s.depth)
                steps));
        0)
    with Prefix_diags ds -> fail_with ds
  end

(* ---------- nl sql-gen ---------- *)

(* [--authed DIR=@NAME] pairs *)
let authed_arg a =
  match String.index_opt a '=' with
  | Some i when i > 0 && i + 2 < String.length a && a.[i + 1] = '@' -> (String.sub a 0 i, String.sub a (i + 2) (String.length a - i - 2))
  | _ -> usage "--authed %s: expected DIR=@NAME" a

let sql_gen (opts : Driver.opts) ~describe ~out ~authed ~root =
  let t0 = Unix.gettimeofday () in
  let authed = List.map authed_arg authed in
  let json = try Yojson.Safe.from_file describe with Yojson.Json_error m -> usage "%s: %s" describe m in
  let ds = match Sql_gen.run ~source:(Filename.basename describe) ~describe:json ~out ~authed ~root with Ok ws -> ws | Error ds -> ds in
  Driver.print_diags opts ds ~elapsed_ms:(elapsed t0);
  Driver.exit_code ds opts
