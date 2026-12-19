type page = Default | Template of string
type args = {
  serve_dir : string; mount : string; page : page; assets : string option; tracked : bool; name : string;
  project : string option }

exception D of Diag.t

let marker = "<!-- nl:head -->"

let clip ?n p = Stamp.clip ?n p

let fail serve_dir code msg = raise (D (Diag.make ~code ~span:{ Loc.dummy with file = serve_dir } ~path:[] msg))
let bad a msg = fail a.serve_dir "build/bad-argument" msg

let is_dir = Fs.is_dir
let is_link = Fs.is_link
let exists = Fs.exists
let read = Fs.read
let mkdir_p = Fs.mkdir_p
let write = Fs.write
let rm_rf = Fs.rm_rf

(* absolute, symlink-resolved on the longest existing prefix, no trailing slash *)
let norm p =
  let p = if Filename.is_relative p then Filename.concat (Sys.getcwd ()) p else p in
  let rec go p suffix =
    match Unix.realpath p with
    | r -> List.fold_left Filename.concat r suffix
    | exception _ ->
        let parent = Filename.dirname p in
        if parent = p then List.fold_left Filename.concat p suffix else go parent (Filename.basename p :: suffix)
  in
  let r = go p [] in
  if String.length r > 1 && r.[String.length r - 1] = '/' then String.sub r 0 (String.length r - 1) else r

let inside ~dir p = p = dir || String.starts_with ~prefix:(dir ^ "/") p

let count_marker s =
  let n = String.length marker and c = ref 0 in
  let i = ref 0 in
  while !i + n <= String.length s do
    if String.sub s !i n = marker then (incr c; i := !i + n) else incr i
  done;
  !c

(* every package dune emitted under out/node_modules (the runtime, Js, nl_rt.mel and each required melange
   library), sorted: all are copied into rt-<hash>, digested and mapped, so the import map always matches *)
let packages ~out =
  let nm = Filename.concat out "node_modules" in
  List.sort compare
    (* a symlinked package is listed (and refused by [assemble]), never silently left out *)
    (List.filter (fun n -> Fs.is_dir (Filename.concat nm n)) (try Array.to_list (Sys.readdir nm) with Sys_error _ -> []))

let check_mount a =
  let m = a.mount in
  let n = String.length m in
  let plain = ref true in
  String.iter (function '<' | '>' | '"' | '&' | '\'' | '\\' | ' ' | '\t' | '\n' | '\r' -> plain := false | _ -> ()) m;
  if n < 1 || (m.[0] <> '/' && m <> "./") || m.[n - 1] <> '/' || not !plain then
    bad a (Printf.sprintf "mount `%s` must start and end with `/` and hold no quote, angle bracket or space; for example `/app/`" (clip m))

(* the template text, read once and checked for exactly one marker *)
let template a =
  match a.page with
  | Default -> None
  | Template t ->
      (match try Some (read t) with Sys_error _ -> None with
      | None -> bad a (Printf.sprintf "page template `%s` cannot be read; name an existing file" (clip t))
      | Some s ->
          if count_marker s <> 1 then
            bad a (Printf.sprintf "page template `%s` needs exactly one `%s`; add it where the scripts go" (clip t) marker);
          Some s)

let strip_slashes p =
  let d = ref p in
  while String.length !d > 1 && !d.[String.length !d - 1] = '/' do d := String.sub !d 0 (String.length !d - 1) done;
  !d

(* strip trailing slashes so <DIR>.tmp and <DIR>.old are siblings; a bare "/" is refused *)
let clean_dir a =
  let d = strip_slashes a.serve_dir in
  if d = "/" || d = "" then bad a "serve dir is the filesystem root; name a directory of its own";
  { a with serve_dir = d }

let project_marker = "nl-build-project"
let project_marker_text = "written by nl build; src/ and bin/ are regenerated\n"

let project_dir a =
  match a.project with Some p -> strip_slashes p | None -> strip_slashes a.serve_dir ^ ".build"

(* PDIR: nl owns its src/ and bin/, so an existing non-empty PDIR must carry nl's marker; it may not
   overlap the serve dir *)
let check_project a =
  let pdir = project_dir a in
  let sd = norm a.serve_dir and pd = norm pdir in
  if inside ~dir:sd pd || inside ~dir:pd sd then
    bad a (Printf.sprintf "project dir `%s` overlaps the serve dir; name a directory beside it" (clip pdir));
  let sw = strip_slashes a.serve_dir in
  if List.exists (fun n -> inside ~dir:(norm n) pd || inside ~dir:pd (norm n)) [ sw ^ ".tmp"; sw ^ ".old" ] then
    bad a (Printf.sprintf "project dir `%s` overlaps the swap dirs `.tmp`/`.old`; name a directory beside them" (clip pdir));
  if is_link pdir then bad a (Printf.sprintf "project dir `%s` is a symlink; name the directory itself" (clip pdir))
  else if exists pdir then
    if not (is_dir pdir) then
      bad a (Printf.sprintf "project dir `%s` is not a directory; name an empty project directory" (clip pdir))
    else if Sys.readdir pdir <> [||] && not (exists (Filename.concat pdir project_marker)) then
      bad a (Printf.sprintf "`%s` exists and was not written by `nl build`; name an empty project directory" (clip pdir))

(* returns the normalised args and the template text *)
let check_args a =
  let a = clean_dir a in
  check_mount a;
  let tpl = template a in
  check_project a;
  let sd = norm a.serve_dir and pd = norm (project_dir a) in
  (match a.page with
  | Template t when inside ~dir:sd (norm t) || inside ~dir:pd (norm t) ->
      bad a (Printf.sprintf "page template `%s` is inside the serve or project dir; name a source file outside them" (clip t))
  | _ -> ());
  (match a.assets with
  | None -> ()
  | Some d ->
      let nd = norm d in
      if inside ~dir:sd nd || inside ~dir:pd nd then
        bad a (Printf.sprintf "assets `%s` is inside the serve or project dir; name a source directory outside them" (clip d))
      else if inside ~dir:nd sd || inside ~dir:nd pd then
        bad a (Printf.sprintf "assets `%s` holds the serve or project dir; name a directory of assets only" (clip d))
      else if is_link d then bad a (Printf.sprintf "assets `%s` is a symlink; name the directory itself" (clip d))
      else if not (is_dir d) then bad a (Printf.sprintf "assets `%s` is not a directory; name an existing directory" (clip d)));
  (* the swap's names: nl removes them only when they are its own leftovers (empty, or holding a stamp) *)
  List.iter
    (fun p ->
      if exists p
         && not (Fs.is_real_dir p && (Sys.readdir p = [||] || exists (Filename.concat p Stamp.stamp_name)))
      then
        fail a.serve_dir "build/not-a-tree"
          (Printf.sprintf "`%s` exists and was not written by `nl build`; remove it or name another serve dir" (clip p)))
    [ a.serve_dir ^ ".tmp"; a.serve_dir ^ ".old" ];
  if is_link a.serve_dir then bad a "serve dir is a symlink; name the directory itself";
  if exists a.serve_dir then begin
    if not (is_dir a.serve_dir) then
      fail a.serve_dir "build/not-a-tree"
        (Printf.sprintf "`%s` exists and is not a directory; name an empty directory" (clip a.serve_dir))
    else if Sys.readdir a.serve_dir <> [||] && not (exists (Filename.concat a.serve_dir Stamp.stamp_name)) then
      fail a.serve_dir "build/not-a-tree"
        (Printf.sprintf "`%s` exists and has no nl build stamp; remove it or name an empty directory" (clip a.serve_dir))
  end;
  (a, tpl)

let io_error a e =
  let os = Fs.os_message e in
  Diag.make ~code:"build/bad-argument" ~span:{ Loc.dummy with file = a.serve_dir } ~path:[]
    (Printf.sprintf "`%s` could not be written (%s); the previous tree is unchanged" (clip a.serve_dir) os)

let guard a f = try f () with (Sys_error _ | Unix.Unix_error _) as e -> raise (D (io_error a e))

let validate_args a = try ignore (check_args a); Ok () with D d -> Error d

(* every regular file under [dir] (relative paths, sorted); a symlink anywhere, the root included, is refused *)
let walk ~refuse dir =
  if is_link dir then refuse dir;
  List.filter_map
    (fun (r, k) -> match (k : Fs.kind) with File -> Some r | Dir -> None | Link -> refuse (Filename.concat dir r); None)
    (Fs.walk dir)

(* over every package copied into rt-<hash>, so the name tracks exactly what is served; a symlink is refused
   (by assemble) before this matters, and skipped here *)
let runtime_digest ~out =
  let nm = Filename.concat out "node_modules" in
  let files =
    List.concat_map
      (fun p ->
        let d = Filename.concat nm p in
        List.map (fun r -> p ^ "/" ^ r) (walk ~refuse:ignore d))
      (packages ~out)
  in
  Source.sha
    (String.concat ""
       (List.map (fun r -> r ^ "\x00" ^ Source.sha (read (Filename.concat nm r)) ^ "\n") (List.sort compare files)))

let import_map ~mount ~r8 ~packages =
  let e k = Printf.sprintf "\"%s/\":\"%srt-%s/%s/\"" k mount r8 k in
  Printf.sprintf "{\"imports\":{%s}}" (String.concat "," (List.map e packages))

let scripts a ~s8 ~r8 ~packages =
  Printf.sprintf "<script type=\"importmap\">%s</script>\n<script type=\"module\" src=\"%sb-%s/bin/main.mjs\"></script>"
    (import_map ~mount:a.mount ~r8 ~packages) a.mount s8

let escape_html s =
  let b = Buffer.create (String.length s) in
  String.iter
    (function
      | '<' -> Buffer.add_string b "&lt;" | '>' -> Buffer.add_string b "&gt;"
      | '&' -> Buffer.add_string b "&amp;" | '"' -> Buffer.add_string b "&quot;" | c -> Buffer.add_char b c)
    s;
  Buffer.contents b

let page_text a tpl ~s8 ~r8 ~packages =
  let sc = scripts a ~s8 ~r8 ~packages in
  match tpl with
  | None ->
      Printf.sprintf
        "<!doctype html>\n<html>\n<head>\n<meta charset=\"utf-8\">\n<title>%s</title>\n</head>\n<body>\n<div id=\"nl-app\"></div>\n%s\n</body>\n</html>\n"
        (escape_html a.name) sc
  | Some s ->
      let n = String.length marker in
      let rec find i = if String.sub s i n = marker then i else find (i + 1) in
      let i = find 0 in
      String.sub s 0 i ^ sc ^ String.sub s (i + n) (String.length s - i - n)

let page_html a ~s8 ~r8 ~packages = try check_mount a; Ok (page_text a (template a) ~s8 ~r8 ~packages) with D d -> Error d

let copy_tree ~refuse src dst =
  List.iter
    (fun r -> write (Filename.concat dst r) (read (Filename.concat src r)))
    (List.sort compare (walk ~refuse src))

let assemble a ~out ~stamp ~s8 =
  try
    let a, tpl = check_args a in
    let refuse p = bad a (Printf.sprintf "`%s` is a symlink; a served tree holds only regular files" (clip p)) in
    let tmp = a.serve_dir ^ ".tmp" and old = a.serve_dir ^ ".old" in
    let packages = packages ~out in
    (* symlinks in out are refused before anything is written *)
    guard a (fun () ->
        List.iter
          (fun d -> let p = Filename.concat out d in if is_link p then refuse p)
          ("bin" :: "src" :: "node_modules" :: List.map (Filename.concat "node_modules") packages));
    let r8 = String.sub (runtime_digest ~out) 0 8 in
    guard a (fun () -> rm_rf tmp; mkdir_p tmp);
    (try
       guard a (fun () ->
           (* a placeholder stamp first: a crash leaves a .tmp nl recognises as its own and removes next time *)
           write (Filename.concat tmp Stamp.stamp_name) "{}";
           let b = Filename.concat tmp ("b-" ^ s8) and rt = Filename.concat tmp ("rt-" ^ r8) in
           copy_tree ~refuse (Filename.concat out "bin") (Filename.concat b "bin");
           if is_dir (Filename.concat out "src") then copy_tree ~refuse (Filename.concat out "src") (Filename.concat b "src");
           let nm = Filename.concat out "node_modules" in
           List.iter (fun p -> copy_tree ~refuse (Filename.concat nm p) (Filename.concat rt p)) packages;
           (match a.assets with Some d -> copy_tree ~refuse d (Filename.concat tmp "assets") | None -> ());
           write (Filename.concat tmp "index.html") (page_text a tpl ~s8 ~r8 ~packages);
           write (Filename.concat tmp "importmap.json") (import_map ~mount:a.mount ~r8 ~packages ^ "\n");
           if not a.tracked then write (Filename.concat tmp ".gitignore") "*\n";
           let sum = Stamp.sum_lines ~dir:tmp in
           write (Filename.concat tmp Stamp.sum_name) sum;
           write (Filename.concat tmp Stamp.stamp_name) (Stamp.to_json (stamp ~tree_digest:(Stamp.tree_digest ~sum))))
     with e -> rm_rf tmp; raise e);
    (* the swap: a failure leaves DIR (restored from .old when it was moved) and no .tmp; when the restore
       itself fails the message says where the previous tree is, and .old is kept *)
    let had = exists a.serve_dir in
    (try
       rm_rf old;
       if had then Sys.rename a.serve_dir old;
       Sys.rename tmp a.serve_dir
     with e ->
       rm_rf tmp;
       if had && (not (exists a.serve_dir)) && exists old then (
         try Sys.rename old a.serve_dir
         with _ ->
           fail a.serve_dir "build/bad-argument"
             (Printf.sprintf "`%s` could not be restored; the previous tree is at `%s.old`" (clip ~n:45 a.serve_dir)
                (clip ~n:45 a.serve_dir)));
       guard a (fun () -> raise e));
    rm_rf old;
    Ok ()
  with D d -> Error d
