open Solution

let failed = ref false

let check name f =
  match f () with
  | true -> print_endline ("PASS " ^ name)
  | false -> failed := true; print_endline ("FAIL " ^ name)
  | exception _ -> failed := true; print_endline ("FAIL " ^ name)

let () =
  check "hidden: length of three" (fun () -> length [ 1; 2; 3 ] = 3);
  check "hidden: length of empty" (fun () -> length [] = 0);
  check "hidden: length of strings" (fun () -> length [ "a"; "b" ] = 2);
  if !failed then exit 1
