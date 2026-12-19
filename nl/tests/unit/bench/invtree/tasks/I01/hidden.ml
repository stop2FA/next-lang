open Solution

let () =
  if half 10 = 5 then print_endline "PASS hidden: half of ten"
  else (print_endline "FAIL hidden: half of ten"; exit 1)
