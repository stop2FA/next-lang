(* nl build: check and emit FILE under a traced read, write and build the dune project in PDIR, then
   assemble the served tree with its stamp. [check] verifies a tree. *)

let diag ~file code msg = Diag.make ~code ~span:{ Loc.dummy with file } ~path:[] msg

exception Refuse of Diag.t

let refuse ~file code fmt = Printf.ksprintf (fun m -> raise (Refuse (diag ~file code m))) fmt

(* [p] relative to [from], both absolute and normalised; [..] where p is outside from, "." for from itself *)
let relative ~from p =
  let segs s = List.filter (( <> ) "") (String.split_on_char '/' s) in
  let rec drop a b = match (a, b) with x :: a', y :: b' when x = y -> drop a' b' | _ -> (a, b) in
  let up, down = drop (segs from) (segs p) in
  match List.map (fun _ -> "..") up @ down with [] -> "." | l -> String.concat "/" l

(* the first line of [argv]'s stdout; None when it cannot run, fails or prints nothing. The child is
   reaped on every path. *)
let tool_version argv =
  match Unix.open_process_args_in argv.(0) argv with
  | exception (Unix.Unix_error _ | Sys_error _) -> None
  | ic -> (
      let out = try Some (In_channel.input_all ic) with Sys_error _ | End_of_file -> None in
      let status = try Some (Unix.close_process_in ic) with Unix.Unix_error _ | Sys_error _ -> None in
      match (out, status) with
      | Some s, Some (Unix.WEXITED 0) -> (
          match String.split_on_char '\n' (String.trim s) with l :: _ when String.trim l <> "" -> Some (String.trim l) | _ -> None)
      | _ -> None)

(* PDIR's src/ or bin/, removed without following a symlink; a failure is raised, never swallowed *)
let rec remove_strict p =
  match Unix.lstat p with
  | exception Unix.Unix_error (Unix.ENOENT, _, _) -> ()
  | { Unix.st_kind = S_DIR; _ } ->
      Array.iter (fun e -> remove_strict (Filename.concat p e)) (Sys.readdir p);
      Unix.rmdir p
  | _ -> Unix.unlink p

(* the assets directory and everything below it, directories included (a file added anywhere changes a
   listing); symlinks are left to [Tree.assemble], which refuses them *)
let asset_paths d =
  d :: List.filter_map (fun (r, k) -> match (k : Fs.kind) with Link -> None | _ -> Some (Filename.concat d r)) (Fs.walk d)

let run (opts : Driver.opts) (args : Tree.args) ~name ~file =
  let t0 = Unix.gettimeofday () in
  let serve_dir = Tree.strip_slashes args.serve_dir in
  let pdir = Tree.project_dir args in
  try
    (* the ocaml target has no served tree; refused before the source is read *)
    if opts.target = Target.Ocaml then
      refuse ~file "build/target-unsupported" "`nl build` writes a melange served tree; a native program is `nl build --native FILE --out DIR`";
    (match Tree.validate_args args with Ok () -> () | Error d -> raise (Refuse d));
    let (a, emitted), trace =
      Source.tracing (fun () ->
          let src = Driver.read_bytes file in
          let a, r = Driver.check_and_emit_opts opts ~file src in
          match (r, a.tast) with
          | Ok o, Some f -> (a, Some (o, Tools.emit_project_files opts ~name ~file o f))
          | _ -> (a, None))
    in
    match emitted with
    | None -> Tools.fail ~trust:a.trust ~contracts:a.contracts opts ~t0 a.diags
    | Some (_, Error d) -> Tools.fail ~trust:a.trust ~contracts:a.contracts opts ~t0 (a.diags @ [ d ])
    | Some (o, Ok p) -> (
        let fail d = Tools.fail ~trust:a.trust ~contracts:a.contracts opts ~t0 (a.diags @ [ d ]) in
        if not (List.mem_assoc "bin/main.ml" p.files) then
          fail (diag ~file "build/bad-argument"
                  (Printf.sprintf "`%s` defines no melange main; a served tree needs (fn main ((env : Ui.env)) : unit ...) as its entry"
                     (Stamp.clip ~n:50 file)))
        else begin
          (* the tools are recorded in the stamp: one that cannot run is refused before any write *)
          let tool prog install =
            match tool_version [| prog; "--version" |] with
            | Some v -> (prog, v)
            | None ->
                refuse ~file:serve_dir "build/bad-argument" "`%s --version` could not run; install %s or fix PATH" prog install
          in
          let dune = tool "dune" "dune" in
          let melc = tool "melc" "Melange" in
          let tools = [ dune; melc; ("ocamlformat", Emit_file.required_version) ] in
          (try List.iter (fun d -> remove_strict (Filename.concat pdir d)) [ "src"; "bin" ]
           with (Unix.Unix_error _ | Sys_error _) as e ->
             let os = Fs.os_message e in
             refuse ~file:serve_dir "build/bad-argument" "project dir `%s` could not be cleared (%s); fix its permissions"
               (Stamp.clip ~n:50 pdir) os);
          Dune_gen.write ~dir:pdir ((".gitignore", "*\n") :: (Tree.project_marker, Tree.project_marker_text) :: p.files);
          match Tools.build_project ~dir:pdir ~file a o p with
          | Error d -> fail d
          | Ok () -> (
              let out = List.fold_left Filename.concat pdir [ "_build"; "default"; "bin"; "out" ] in
              let compiler = Compiler_id.id () in
              (* FILE's realpath, once: root and entry both derive from it, so they agree for a symlinked FILE *)
              let real = Tree.norm (Source.trace_path file) in
              let root = Filename.dirname real in
              let sd = Tree.norm serve_dir in
              let rel p = relative ~from:root (Tree.norm p) in
              let extra =
                (match args.page with Tree.Template t -> [ t ] | Default -> [])
                @ (match args.assets with Some d -> asset_paths d | None -> [])
              in
              let seen = Hashtbl.create 16 in
              let inputs =
                List.filter_map
                  (fun (p, o) ->
                    let r = rel p in
                    if Hashtbl.mem seen r then None else (Hashtbl.add seen r (); Some (r, o)))
                  (trace @ List.map (fun p -> (p, Source.observe p)) extra)
                |> List.sort (fun (x, _) (y, _) -> compare x y)
              in
              let flags =
                (match name with Some n -> [ "--name"; n ] | None -> [])
                @ (if args.mount <> "./" then [ "--mount"; args.mount ] else [])
                @ (match args.page with Tree.Template t -> [ "--page"; rel t ] | Default -> [])
                @ (match args.assets with Some d -> [ "--assets"; rel d ] | None -> [])
                @ (if args.tracked then [ "--tracked" ] else [])
                @ if opts.runtime_checks then [ "--runtime-checks" ] else []
              in
              let runtime_digest = Tree.runtime_digest ~out in
              let source_digest = Stamp.source_digest ~compiler ~flags ~tools ~runtime_digest ~inputs in
              let s8 = String.sub source_digest 0 8 in
              let stamp ~tree_digest =
                { Stamp.schema = 1; nl = "0.0"; compiler; target = "melange"; tools; runtime_digest;
                  entry = relative ~from:sd real; root = relative ~from:sd root; flags; inputs;
                  source_digest; tree_digest }
              in
              match Tree.assemble args ~out ~stamp ~s8 with
              | Error d -> fail d
              | Ok () ->
                  let json =
                    `Assoc
                      [ ("serve_dir", `String serve_dir); ("project", `String pdir);
                        ("entry", `String (Printf.sprintf "b-%s/bin/main.mjs" s8)); ("source_digest", `String source_digest) ]
                  in
                  Tools.print_result ~trust:a.trust ~contracts:a.contracts opts ~t0 a.diags json (fun () -> ());
                  0)
        end)
  with Refuse d -> Tools.fail opts ~t0 [ d ]

let check (opts : Driver.opts) ~dir =
  let t0 = Unix.gettimeofday () in
  match Stamp.check ~dir ~compiler:(Compiler_id.id ()) with
  | Ok t ->
      Tools.print_result opts ~t0 []
        (`Assoc [ ("serve_dir", `String dir); ("fresh", `Bool true); ("source_digest", `String t.source_digest) ])
        (fun () -> Out.print_endline (Printf.sprintf "`%s`: fresh (stamp %s)" dir (String.sub t.source_digest 0 (min 8 (String.length t.source_digest)))));
      0
  | Error f -> Tools.fail opts ~t0 [ Stamp.diag ~dir f ]

let discover = Tree_guard.discover
let guard = Tree_guard.guard
