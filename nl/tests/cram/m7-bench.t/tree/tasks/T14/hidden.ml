open Solution

let failed = ref false

let check name f =
  match f () with
  | true -> print_endline ("PASS " ^ name)
  | false -> failed := true; print_endline ("FAIL " ^ name)
  | exception _ -> failed := true; print_endline ("FAIL " ^ name)

let () =
  check "hidden: empty" (fun () -> match parse_age "" with Error Empty -> true | _ -> false);
  check "hidden: too long" (fun () -> match parse_age "1234" with Error TooLong -> true | _ -> false);
  check "hidden: too long letters" (fun () -> match parse_age "abcd" with Error TooLong -> true | _ -> false);
  check "hidden: not a number" (fun () -> match parse_age "12a" with Error (NotANumber s) -> s = "12a" | _ -> false);
  check "hidden: negative is not a number" (fun () -> match parse_age "-5" with Error (NotANumber s) -> s = "-5" | _ -> false);
  check "hidden: out of range" (fun () -> match parse_age "151" with Error (OutOfRange n) -> n = 151 | _ -> false);
  check "hidden: upper bound" (fun () -> match parse_age "150" with Ok n -> n = 150 | _ -> false);
  check "hidden: leading zeros" (fun () -> match parse_age "007" with Ok n -> n = 7 | _ -> false);
  if !failed then exit 1
