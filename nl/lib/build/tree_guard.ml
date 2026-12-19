(* `nl test` refuses a stale served tree: one named with --serve-dir, or one discovered for the file.
   Below Tools (which Build uses), so test_files can call it; Build re-exports both functions. No
   melc: it hashes files and reads JSON. *)

let realpath p = try Some (Unix.realpath p) with Unix.Unix_error _ -> None

(* DIR's stamp lists [target] (a realpath) among its inputs, each resolved as DIR/root/path *)
let lists ~dir ~target =
  match
    Option.bind
      (Fs.read_opt (Filename.concat dir Stamp.stamp_name))
      Stamp.of_json
  with
  | None -> false
  | Some t ->
      let base = Filename.concat dir t.root in
      List.exists (fun (p, _) -> realpath (Filename.concat base p) = Some target) t.inputs

let is_real_dir = Fs.is_real_dir

let discover ~cwd ~file =
  match realpath file with
  | None -> []
  | Some target ->
      let subs =
        (try Array.to_list (Sys.readdir cwd) with Sys_error _ -> [])
        |> List.filter (fun d -> is_real_dir (Filename.concat cwd d))
        |> List.sort compare
      in
      List.filter (fun d -> lists ~dir:(if d = "." then cwd else Filename.concat cwd d) ~target) ("." :: subs)

let guard ~serve_dirs ~serve_check ~file =
  if not serve_check then None
  else
    let dirs = List.sort compare (serve_dirs @ discover ~cwd:"." ~file) in
    let seen = Hashtbl.create 8 in
    let dirs =
      List.filter
        (fun d ->
          let k = Option.value (realpath d) ~default:d in
          if Hashtbl.mem seen k then false else (Hashtbl.add seen k (); true))
        dirs
    in
    let compiler = Compiler_id.id () in
    List.find_map
      (fun dir -> match Stamp.check ~dir ~compiler with Ok _ -> None | Error f -> Some (Stamp.diag ~dir f))
      dirs
