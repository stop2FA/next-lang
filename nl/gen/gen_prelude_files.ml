(* Emits prelude_files.ml: [let files = [ (module, contents); ... ]] for the given .nli files.
   Module name = capitalised basename; "stdlib" is the top-level file and maps to "".
   Files are sorted by basename, so the output does not depend on argument order. *)
let () =
  let paths = List.sort (fun a b -> compare (Filename.basename a) (Filename.basename b)) (List.tl (Array.to_list Sys.argv)) in
  print_string "let files = [\n";
  List.iter
    (fun p ->
      let base = Filename.remove_extension (Filename.basename p) in
      let m = if base = "stdlib" then "" else String.capitalize_ascii base in
      let src = In_channel.with_open_bin p In_channel.input_all in
      let needle = "|nlipre}" in
      let n = String.length src and k = String.length needle in
      let rec has i = i + k <= n && (String.sub src i k = needle || has (i + 1)) in
      if has 0 then failwith (p ^ ": contains " ^ needle);
      Printf.printf "  (%S, {nlipre|%s|nlipre});\n" m src)
    paths;
  print_string "]\n"
