type t = {
  schema : int; nl : string; compiler : string; target : string; tools : (string * string) list;
  runtime_digest : string; entry : string; root : string; flags : string list;
  inputs : (string * Source.obs) list; source_digest : string; tree_digest : string }

let stamp_name = "nl-build.json"
let sum_name = "nl-build.sum"
let sha = Source.sha

(* keep the last [n] bytes of a long path, with a leading ellipsis (never inside a UTF-8 scalar), so a
   message stays within 160 bytes whatever the path *)
let clip ?(n = 60) p =
  if String.length p <= n then p
  else begin
    let k = ref (String.length p - n) in
    while !k < String.length p && Char.code p.[!k] land 0xC0 = 0x80 do incr k done;
    "…" ^ String.sub p !k (String.length p - !k)
  end

let sort_inputs l = List.sort (fun (a, _) (b, _) -> compare a b) l

let source_digest ~compiler ~flags ~tools ~runtime_digest ~inputs =
  let tools = List.map (fun (k, v) -> k ^ "=" ^ v) (List.sort compare tools) in
  let ins = List.map (fun (p, o) -> p ^ Yojson.Safe.to_string (Source.obs_json o)) (sort_inputs inputs) in
  sha (String.concat "\x00" ((compiler :: flags) @ tools @ (runtime_digest :: ins)))

let to_json t =
  let str s = `String s in
  let j =
    `Assoc
      [ ("compiler", str t.compiler); ("entry", str t.entry);
        ("flags", `List (List.map str t.flags));
        ("inputs", `List (List.map (fun (p, o) -> `List [ str p; Source.obs_json o ]) t.inputs));
        ("nl", str t.nl); ("root", str t.root); ("runtime_digest", str t.runtime_digest);
        ("schema", `Int t.schema); ("source_digest", str t.source_digest); ("target", str t.target);
        ("tools", `Assoc (List.map (fun (k, v) -> (k, str v)) (List.sort compare t.tools)));
        ("tree_digest", str t.tree_digest) ]
  in
  Yojson.Safe.to_string j

let of_json s =
  let open Yojson.Safe.Util in
  try
    let j = Yojson.Safe.from_string s in
    if member "schema" j <> `Int 1 then failwith "schema";
    let str k = to_string (member k j) in
    let inputs =
      List.map
        (function
          | `List [ `String p; o ] -> (
              match Source.obs_of_json o with Some o -> (p, o) | None -> failwith "obs")
          | _ -> failwith "input")
        (to_list (member "inputs" j))
    in
    Some
      { schema = to_int (member "schema" j); nl = str "nl"; compiler = str "compiler"; target = str "target";
        tools = List.map (fun (k, v) -> (k, to_string v)) (to_assoc (member "tools" j));
        runtime_digest = str "runtime_digest"; entry = str "entry"; root = str "root";
        flags = List.map to_string (to_list (member "flags" j)); inputs;
        source_digest = str "source_digest"; tree_digest = str "tree_digest" }
  with _ -> None

(* every file of the tree except the stamp and the sum, with its sha; a symlink is listed with the sha of
   its link text (never followed), so a link nl did not write differs from the sum *)
let sum_entries ~dir =
  List.filter_map
    (fun (r, k) ->
      match (k : Fs.kind) with
      | Dir -> None
      | _ when r = stamp_name || r = sum_name -> None
      | Link -> Some (r, sha ("symlink\x00" ^ (try Unix.readlink (Filename.concat dir r) with Unix.Unix_error _ -> "")))
      | File -> Some (r, sha (Option.value ~default:"" (Fs.read_opt (Filename.concat dir r)))))
    (Fs.walk dir)

let sum_lines ~dir = String.concat "" (List.map (fun (r, h) -> h ^ "  " ^ r ^ "\n") (sum_entries ~dir))
let tree_digest ~sum = sha sum

type failure = No_stamp | Tree_modified of string | Compiler_changed | Stale of string

let read = Fs.read_opt

(* the path of a sum line: after the two-space separator *)
let line_path l = match String.index_opt l ' ' with Some i when i + 2 <= String.length l -> String.sub l (i + 2) (String.length l - i - 2) | _ -> l

let first_differing ~now ~recorded =
  let rec go a b =
    match (a, b) with
    | [], [] -> None
    | x :: a', y :: b' -> if x = y then go a' b' else Some (min_path (line_path x) (line_path y))
    | x :: _, [] | [], x :: _ -> Some (line_path x)
  and min_path p q = if compare p q <= 0 then p else q in
  go now recorded

let check ~dir ~compiler =
  match Option.bind (read (Filename.concat dir stamp_name)) of_json with
  | None -> Error No_stamp
  | Some t -> (
      let now = sum_lines ~dir in
      let recorded = Option.value ~default:"" (read (Filename.concat dir sum_name)) in
      let lines s = String.split_on_char '\n' s |> List.filter (( <> ) "") in
      let differs = now <> recorded || tree_digest ~sum:recorded <> t.tree_digest in
      match first_differing ~now:(lines now) ~recorded:(lines recorded) with
      | Some p -> Error (Tree_modified p)
      | None when differs -> Error (Tree_modified sum_name)
      | None
        when source_digest ~compiler:t.compiler ~flags:t.flags ~tools:t.tools ~runtime_digest:t.runtime_digest ~inputs:t.inputs
             <> t.source_digest ->
          (* the stamp is not covered by the sum: its own digest is its integrity *)
          Error (Tree_modified stamp_name)
      | None ->
          if t.compiler <> compiler then Error Compiler_changed
          else
            let base = Filename.concat dir t.root in
            let ordered = List.sort (fun (a, _) (b, _) -> compare (String.length a, a) (String.length b, b)) t.inputs in
            match List.find_opt (fun (p, o) -> Source.observe (Filename.concat base p) <> o) ordered with
            | Some (p, _) -> Error (Stale p)
            | None -> Ok t)

let diag ~dir f =
  let file = Filename.concat dir stamp_name in
  let d = clip ~n:50 dir in
  let code, msg =
    match f with
    | No_stamp ->
        (* DIR twice: 71 fixed bytes + 2 x 43 *)
        let d = clip ~n:40 dir in
        ( "build/no-stamp",
          Printf.sprintf "`%s` has no nl build stamp; it was not written by `nl build --serve-dir %s`" d d )
    | Tree_modified p ->
        ("build/tree-modified", Printf.sprintf "`%s` differs from its stamp; files in a served tree are written only by `nl build`" (clip ~n:70 (dir ^ "/" ^ p)))
    | Compiler_changed -> ("build/compiler-changed", Printf.sprintf "`%s` was built by another nl; run `nl build` again" d)
    | Stale p -> ("build/stale-tree", Printf.sprintf "`%s` was built from other sources (`%s` changed); run `nl build` again" (clip ~n:44 dir) (clip ~n:36 p))
  in
  Diag.make ~code ~span:{ Loc.dummy with file } ~path:[] msg
