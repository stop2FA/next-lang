type key = string

let sep = "\x00"

(* The cache is below the solver in the dependency order, so it holds the pinned version/options. *)
let z3_version = "4.13.3"
let options = "smt.random_seed=0;sat.random_seed=0;model=true;logic=QF_UFLIA"

let key ~version ~script ~rlimit =
  let s = String.concat sep [ Logic.canonical script; version; options; string_of_int rlimit ] in
  Digestif.SHA256.(to_hex (digest_string s))

let dir () =
  let base =
    match Sys.getenv_opt "XDG_CACHE_HOME" with
    | Some d when d <> "" -> d
    | _ -> Filename.concat (Option.value (Sys.getenv_opt "HOME") ~default:".") ".cache"
  in
  Filename.concat (Filename.concat base "nl") "z3"

let path k = Filename.concat (dir ()) (k ^ ".json")

let lookup k =
  try Some (Yojson.Safe.from_file (path k)) with _ -> None

let rec mkdir_p d =
  if not (Sys.file_exists d) then begin
    mkdir_p (Filename.dirname d);
    try Sys.mkdir d 0o755 with Sys_error _ -> ()
  end

let store k j =
  try
    mkdir_p (dir ());
    let tmp = Filename.temp_file ~temp_dir:(dir ()) "tmp" ".part" in
    (try
       Out_channel.with_open_bin tmp (fun oc -> output_string oc (Yojson.Safe.to_string j));
       Sys.rename tmp (path k)
     with e -> (try Sys.remove tmp with _ -> ()); raise e)
  with _ -> ()
