let exists p = try ignore (Unix.lstat p); true with Unix.Unix_error _ -> false
let is_link p = try (Unix.lstat p).Unix.st_kind = Unix.S_LNK with Unix.Unix_error _ -> false
let is_dir p = try Sys.is_directory p with Sys_error _ -> false
let is_real_dir p = try (Unix.lstat p).Unix.st_kind = Unix.S_DIR with Unix.Unix_error _ -> false
let read p = In_channel.with_open_bin p In_channel.input_all
let read_opt p = try Some (read p) with Sys_error _ -> None

let rec mkdir_p d =
  if not (exists d) then begin
    mkdir_p (Filename.dirname d);
    try Sys.mkdir d 0o755 with Sys_error _ when is_dir d -> ()
  end

let write p s =
  mkdir_p (Filename.dirname p);
  Out_channel.with_open_bin p (fun oc -> output_string oc s)

let rec rm_rf p =
  if not (is_real_dir p) then (try Sys.remove p with Sys_error _ -> ())
  else begin
    Array.iter (fun n -> rm_rf (Filename.concat p n)) (try Sys.readdir p with Sys_error _ -> [||]);
    try Sys.rmdir p with Sys_error _ -> ()
  end

type kind = File | Link | Dir

let walk dir =
  let rec go rel acc =
    let full = if rel = "" then dir else Filename.concat dir rel in
    let names = try Sys.readdir full with Sys_error _ -> [||] in
    Array.fold_left
      (fun acc n ->
        let r = if rel = "" then n else rel ^ "/" ^ n in
        let p = Filename.concat dir r in
        if is_link p then (r, Link) :: acc else if is_real_dir p then go r ((r, Dir) :: acc) else (r, File) :: acc)
      acc names
  in
  List.sort compare (go "" [])

let os_message e =
  let m = match e with Sys_error m -> m | Unix.Unix_error (c, _, _) -> Unix.error_message c | e -> Printexc.to_string e in
  if String.length m > 40 then String.sub m 0 40 else m
