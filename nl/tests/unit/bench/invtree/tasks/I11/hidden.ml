open Solution

(* the solution may shadow these; the harness uses the Stdlib ones *)
let ( = ) = Stdlib.( = )
let exit = Stdlib.exit
let print_endline = Stdlib.print_endline
let ref = Stdlib.ref
let ( ! ) = Stdlib.( ! )
let not = Stdlib.not

let failed = ref false

let check name f =
  match f () with
  | true -> print_endline ("PASS " ^ name)
  | false -> failed := true; print_endline ("FAIL " ^ name)
  | exception _ -> failed := true; print_endline ("FAIL " ^ name)

let full = List.init 1000 (fun _ -> { sku = "x"; qty = 1; price = 1 })

let () =
  check "hidden: add_line accepts a line within the cap" (fun () ->
      add_line (empty_order 5) { sku = "A"; qty = 5; price = 100 }
      = Ok { cap = 5; lines = [ { sku = "A"; qty = 5; price = 100 } ] });
  check "hidden: add_line prepends to the lines" (fun () ->
      add_line { cap = 9; lines = [ { sku = "A"; qty = 1; price = 100 } ] } { sku = "B"; qty = 2; price = 7 }
      = Ok { cap = 9; lines = [ { sku = "B"; qty = 2; price = 7 }; { sku = "A"; qty = 1; price = 100 } ] });
  check "hidden: add_line rejects a line over the cap" (fun () ->
      add_line (empty_order 3) { sku = "A"; qty = 4; price = 100 } = Error OverCap);
  check "hidden: add_line rejects a 1001st line" (fun () ->
      add_line { cap = 2; lines = full } { sku = "y"; qty = 1; price = 1 } = Error TooManyLines);
  check "hidden: OverCap is checked before TooManyLines" (fun () ->
      add_line { cap = 2; lines = full } { sku = "y"; qty = 3; price = 1 } = Error OverCap);
  check "hidden: report_total sums qty times price" (fun () ->
      report_total
        { cap = 1_000_000;
          lines =
            [ { sku = "a"; qty = 2; price = 150 }; { sku = "b"; qty = 1; price = 999 };
              { sku = "c"; qty = 1_000_000; price = 1_000_000_000 } ] }
      = 1_000_000_000_001_299);
  check "hidden: the empty order totals zero" (fun () -> report_total (empty_order 1) = 0);
  if !failed then exit 1
