(* Prints the runtime-id of nl_rt: the hex BLAKE2b-256 of the given files, sorted by path, each fed
   as path NUL decimal-length NUL bytes, so a renamed, moved, added or removed file changes it as an edit does.
   The paths are relative to nl/rt (the rule's directory), so the id does not depend on where the checkout is. *)

(* A first line [# N "path"] is dropped: dune's copy_files# writes it into a copied file
   (https/https_origin.ml) with the source's path from the workspace root, so the id would otherwise change with the
   directory dune is run from. What is hashed is the source file's own text. *)
let strip_directive s =
  let n = String.length s in
  let line_end = match String.index_opt s '\n' with Some i -> i | None -> n in
  let line = String.sub s 0 line_end in
  let is_digit c = c >= '0' && c <= '9' in
  let directive =
    String.length line >= 5
    && String.starts_with ~prefix:"# " line
    && is_digit line.[2]
    &&
    match String.index_from_opt line 2 ' ' with
    | Some sp ->
        String.for_all is_digit (String.sub line 2 (sp - 2))
        && sp + 2 < String.length line
        && line.[sp + 1] = '"'
        && line.[String.length line - 1] = '"'
    | None -> false
  in
  if directive then String.sub s (min n (line_end + 1)) (n - min n (line_end + 1)) else s

let () =
  let paths = List.sort_uniq compare (List.tl (Array.to_list Sys.argv)) in
  let b = Buffer.create 65536 in
  List.iter
    (fun p ->
      let s = strip_directive (In_channel.with_open_bin p In_channel.input_all) in
      Buffer.add_string b p;
      Buffer.add_char b '\000';
      Buffer.add_string b (string_of_int (String.length s));
      Buffer.add_char b '\000';
      Buffer.add_string b s)
    paths;
  print_string (Digest.BLAKE256.to_hex (Digest.BLAKE256.string (Buffer.contents b)))
