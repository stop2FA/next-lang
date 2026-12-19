type cents = int
type qty = int
type line = { sku : string; qty : qty; price : cents }
type order = { cap : qty; lines : line list }
type add_error = OverCap | TooManyLines

let max_lines = 1000
let empty_order cap = { cap; lines = [] }

let add_line o l =
  if l.qty > o.cap then Error OverCap
  else if List.length o.lines >= max_lines then Error TooManyLines
  else Ok { o with lines = l :: o.lines }

let line_total l = l.qty * l.price
let report_total o = List.fold_left (fun acc l -> acc + line_total l) 0 o.lines
