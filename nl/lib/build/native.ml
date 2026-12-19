(* nl build --native: check and emit FILE, write its dune project into DIR as `nl emit --out` does,
   build it with dune against the nl_rt that findlib resolves (OCAMLPATH, then the switch's lib; never this
   repository's _build unless OCAMLPATH names it), and print the executable's path. Before anything is read or
   written, that nl_rt's runtime-id must equal the one this compiler embeds (Rt_id.digest). *)

let code = "build/runtime-mismatch"

(* the directories findlib (and so dune) searches for nl_rt, in order: OCAMLPATH's entries, then [default] *)
let search_dirs ~ocamlpath ~default =
  let entries = match ocamlpath with Some p when p <> "" -> List.filter (( <> ) "") (String.split_on_char ':' p) | _ -> [] in
  entries @ Option.to_list default

(* the switch's lib: the parent of [ocamlc -where] (…/lib/ocaml), None when ocamlc cannot run *)
let default_lib () =
  match Unix.open_process_args_in "ocamlc" [| "ocamlc"; "-where" |] with
  | exception (Unix.Unix_error _ | Sys_error _) -> None
  | ic -> (
      let out = try Some (In_channel.input_all ic) with Sys_error _ | End_of_file -> None in
      let status = try Some (Unix.close_process_in ic) with Unix.Unix_error _ | Sys_error _ -> None in
      match (out, status) with
      | Some s, Some (Unix.WEXITED 0) when String.trim s <> "" -> Some (Filename.dirname (String.trim s))
      | _ -> None)

type verdict =
  | Matches of string  (** the lib dir whose nl_rt matches *)
  | Differs of { dir : string; installed : string option }  (** [installed]: its runtime-id, None when it has none *)
  | Absent of string list  (** no nl_rt/META in any of these *)

let read_id p = match In_channel.with_open_bin p In_channel.input_all with s -> Some (String.trim s) | exception Sys_error _ -> None

(* [expected]: the runtime-id this compiler was built with *)
let verdict ~expected dirs =
  match List.find_opt (fun d -> Sys.file_exists (Filename.concat d (Filename.concat "nl_rt" "META"))) dirs with
  | None -> Absent dirs
  | Some dir -> (
      match read_id (Filename.concat dir (Filename.concat "nl_rt" "runtime-id")) with
      | Some id when id = expected -> Matches dir
      | installed -> Differs { dir; installed })

let short s = if String.length s > 8 then String.sub s 0 8 else s

let fix_hint =
  "run `opam reinstall nl_rt` from the checkout nl was built from, or put that checkout's nl/_build/install/default/lib first on OCAMLPATH"

(* at most 160 bytes, one line, no final period (the build/* message rule) *)
let message ~expected = function
  | Matches _ -> None
  | Absent dirs ->
      Some
        (Printf.sprintf "no nl_rt in OCAMLPATH or `%s`; install the runtime this nl was built with: `opam reinstall nl_rt` from nl's checkout"
           (Stamp.clip ~n:36 (match List.rev dirs with d :: _ -> d | [] -> "(no switch lib: ocamlc -where failed)")))
  | Differs { dir; installed } ->
      Some
        (Printf.sprintf "nl_rt in `%s` is not this nl's runtime (runtime-id %s, expected %s); run `opam reinstall nl_rt` from nl's checkout"
           (Stamp.clip ~n:32 dir) (match installed with Some id -> short id | None -> "absent") (short expected))

let diag ~file code msg = Diag.make ~code ~span:{ Loc.dummy with file } ~path:[] msg

(* the refusal when the runtime dune would link is not this compiler's, None when it is *)
let runtime_refusal ~file =
  let expected = Rt_id.digest in
  let dirs = search_dirs ~ocamlpath:(Sys.getenv_opt "OCAMLPATH") ~default:(default_lib ()) in
  Option.map
    (fun m -> Diag.make ~code ~span:{ Loc.dummy with file } ~path:[] ~fixes:[ { Diag.title = fix_hint; applicability = Hint; kind = None; cls = Local; edits = [] } ] m)
    (message ~expected (verdict ~expected dirs))

(* [name]: --name as given; [out]: the project dir, made when absent *)
let run (opts : Driver.opts) ~name ~out ~file =
  let t0 = Unix.gettimeofday () in
  let opts = { opts with target = Target.Ocaml } in
  match runtime_refusal ~file with
  | Some d -> Tools.fail opts ~t0 [ d ]
  | None -> (
      let src = Driver.read_bytes file in
      let a, r = Driver.check_and_emit_opts opts ~file src in
      let fail ds = Tools.fail ~trust:a.trust ~contracts:a.contracts opts ~t0 (a.diags @ ds) in
      match (r, a.tast) with
      | Ok o, Some f -> (
          match Tools.emit_project_files opts ~name ~file o f with
          | Error d -> fail [ d ]
          | Ok p when not (List.mem_assoc "bin/main.ml" p.files) ->
              fail
                [ diag ~file "build/bad-argument"
                    (Printf.sprintf "`%s` defines no main; a native executable needs (fn main ((env : Eio.env)) : unit ...) as its entry"
                       (Stamp.clip ~n:50 file)) ]
          | Ok p -> (
              Dune_gen.write ~dir:out p.files;
              match Tools.build_project ~installed:true ~dir:out ~file a o p with
              | Error d -> fail [ d ]
              | Ok () ->
                  let exe = List.fold_left Filename.concat (Tree.norm out) [ "_build"; "default"; "bin"; "main.exe" ] in
                  Tools.print_result ~trust:a.trust ~contracts:a.contracts opts ~t0 a.diags
                    (`Assoc [ ("exe", `String exe) ])
                    (fun () -> Out.print_endline exe);
                  0))
      | _ -> fail [])
