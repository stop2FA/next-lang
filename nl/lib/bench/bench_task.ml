(* The benchmark task tree. Reads plain files with In_channel: the tree is not compiler input, so it
   does not go through Source. Nothing here prints. *)

type lang = Nl | Ocaml

type t = {
  id : string;
  dir : string;
  title : string;
  shared : string;
  given_nl : string option;
  given_ocaml : string option;
  tags : string list;
  hidden_nl : string;
  hidden_ml : string;
  hidden_proof_nl : string option;  (* proof-clients of an invariants task; Some iff tagged *)
  nlis : string list;
  digest : string;
}

let lang_name = function Nl -> "nl" | Ocaml -> "ocaml"
let ext = function Nl -> "nl" | Ocaml -> "ml"
(* the invariants track's domain tags: only on a task that also carries [invariants] *)
let domain_tags = [ "accounts"; "money"; "shipping"; "tax"; "orders"; "invoices"; "pools"; "ranges"; "dates"; "config" ]
(* the collection-invariants subset of the track: also only with [invariants] *)
let track_tags = "collections" :: domain_tags
let known_tags = [ "plain"; "modules"; "errors"; "refinements"; "parallel"; "interop"; "invariants" ] @ track_tags

(* on tag lists, so the report's cells (which keep only the tags) share them *)
let has_invariants tags = List.mem "invariants" tags
let tags_in_bar tags = not (List.exists (fun g -> g = "refinements" || g = "parallel" || g = "invariants") tags)
let sha256_hex s = Digestif.SHA256.(to_hex (digest_string s))

let read_tree_file path =
  try In_channel.with_open_bin path In_channel.input_all
  with Sys_error _ -> raise (Tools.Usage (path ^ ": cannot read"))

let bad id fmt = Printf.ksprintf (fun m -> raise (Tools.Usage (Printf.sprintf "tasks/%s: %s" id m))) fmt

let list_dir path =
  try Array.to_list (Sys.readdir path) |> List.sort compare
  with Sys_error _ -> raise (Tools.Usage (path ^ ": cannot read"))

(* Every file under [dir], as paths relative to it, sorted. *)
let rec files_under dir rel =
  List.concat_map
    (fun name ->
      let r = if rel = "" then name else rel ^ "/" ^ name in
      if Sys.is_directory (Filename.concat dir r) then files_under dir r else [ r ])
    (list_dir (if rel = "" then dir else Filename.concat dir rel))

let digest_of dir =
  let files = List.sort compare (files_under dir "") in
  sha256_hex
    (String.concat "" (List.map (fun r -> r ^ "\x00" ^ read_tree_file (Filename.concat dir r) ^ "\x00") files))

let rec drop_blank = function "" :: r -> drop_blank r | l -> l

(* Lines joined with a final newline, trailing and leading blank lines removed. *)
let block lines =
  match drop_blank (List.rev (drop_blank (List.rev lines))) with [] -> "" | ls -> String.concat "\n" ls ^ "\n"

let parse_task id dir =
  let f name = Filename.concat dir name in
  let need name = if not (Sys.file_exists (f name)) then bad id "missing %s" name in
  List.iter need [ "task.md"; "tags"; "hidden.nl"; "hidden.ml" ];
  let md = read_tree_file (f "task.md") in
  let lines = String.split_on_char '\n' md in
  let title, rest =
    match lines with
    | first :: rest when String.starts_with ~prefix:("# " ^ id ^ ". ") first ->
        (String.sub first (String.length id + 4) (String.length first - String.length id - 4), rest)
    | _ -> bad id "task.md must start with \"# %s. <title>\"" id
  in
  let heading_nl = "## Given (nl)" and heading_ml = "## Given (OCaml)" in
  let is_heading l = l = heading_nl || l = heading_ml in
  let rec until_heading acc = function
    | l :: _ as r when is_heading l -> (List.rev acc, r)
    | l :: r -> until_heading (l :: acc) r
    | [] -> (List.rev acc, [])
  in
  let shared_lines, sections = until_heading [] rest in
  let rec sects acc = function
    | [] -> acc
    | h :: r ->
        let body, r' = until_heading [] r in
        sects ((h, block body) :: acc) r'
  in
  let secs = sects [] sections in
  let given h =
    match List.filter (fun (k, _) -> k = h) secs with
    | [] -> None
    | [ (_, b) ] -> Some b
    | _ -> bad id "duplicate section %s" h
  in
  let tags =
    String.split_on_char ' ' (String.trim (read_tree_file (f "tags"))) |> List.filter (fun s -> s <> "")
  in
  if tags = [] then bad id "tags is empty";
  List.iter (fun g -> if not (List.mem g known_tags) then bad id "unknown tag %s" g) tags;
  let tagged = has_invariants tags in
  List.iter (fun g -> if List.mem g track_tags && not tagged then bad id "%s needs the invariants tag" g) tags;
  let has_proof = Sys.file_exists (f "hidden-proof.nl") in
  if tagged && not has_proof then bad id "hidden-proof.nl is required for an invariants task";
  if has_proof && not tagged then bad id "hidden-proof.nl is only for invariants tasks";
  let nlis =
    if Sys.file_exists (f "given") && Sys.is_directory (f "given") then
      list_dir (f "given") |> List.filter (fun n -> Filename.check_suffix n ".nli") |> List.map (fun n -> "given/" ^ n)
    else []
  in
  {
    id;
    dir;
    title;
    shared = block shared_lines;
    given_nl = given heading_nl;
    given_ocaml = given heading_ml;
    tags;
    hidden_nl = read_tree_file (f "hidden.nl");
    hidden_ml = read_tree_file (f "hidden.ml");
    hidden_proof_nl = (if has_proof then Some (read_tree_file (f "hidden-proof.nl")) else None);
    nlis;
    digest = digest_of dir;
  }

let is_id n =
  String.length n = 3 && (n.[0] = 'T' || n.[0] = 'I') && n.[1] >= '0' && n.[1] <= '9' && n.[2] >= '0' && n.[2] <= '9'

let load_all out =
  let root = Filename.concat out "tasks" in
  list_dir root
  |> List.filter (fun n -> is_id n && Sys.is_directory (Filename.concat root n))
  |> List.map (fun n -> parse_task n (Filename.concat root n))

let digest t = t.digest
let set_digest ts = sha256_hex (String.concat "\n" (List.map digest ts))

let select spec ts =
  match spec with
  | None -> ts
  | Some spec ->
      let known id =
        if not (List.exists (fun t -> t.id = id) ts) then
          raise (Tools.Usage (Printf.sprintf "--tasks: unknown task %s" id))
      in
      let ranges =
        String.split_on_char ',' spec
        |> List.map String.trim
        |> List.filter (fun s -> s <> "")
        |> List.map (fun item ->
               match String.split_on_char '-' item with
               | [ a ] -> (a, a)
               | [ a; b ] -> (a, b)
               | _ -> raise (Tools.Usage (Printf.sprintf "--tasks: bad item %s" item)))
      in
      List.iter (fun (a, b) -> known a; known b) ranges;
      List.filter (fun t -> List.exists (fun (a, b) -> a <= t.id && t.id <= b) ranges) ts

let text_for t lang =
  match (match lang with Nl -> t.given_nl | Ocaml -> t.given_ocaml) with
  | None -> t.shared
  | Some g -> t.shared ^ "\n" ^ g

let invariants t = has_invariants t.tags
let in_bar t = tags_in_bar t.tags

let count_sub s sub =
  let n = String.length s and m = String.length sub in
  let rec go i acc = if i + m > n then acc else if String.sub s i m = sub then go (i + m) (acc + 1) else go (i + 1) acc in
  go 0 0

let hidden_count t = function
  | Nl -> count_sub t.hidden_nl "(test \"hidden:" + count_sub t.hidden_nl "(test-io \"hidden:"
  | Ocaml -> count_sub t.hidden_ml "check \"hidden: "
