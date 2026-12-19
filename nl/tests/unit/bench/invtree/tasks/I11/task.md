# I11. Cart quantity caps

A cart has a per-line quantity cap. Write an order whose per-line cap is part of its type, kept by the only function that adds a line, and a total proved to be the sum of the line totals.

Business rules, stated as invariants:
- A price is a whole number of cents in [0, 10^9]. A quantity is a whole number in [1, 10^6]. A line has an SKU, a quantity and a unit price.
- An order has a cap (a quantity) and a list of lines. Every line of an order has a quantity at most the order's cap. An order has at most 1000 lines.
- `empty_order cap` is the order with that cap and no lines.
- `add_line o l` is the only way to add a line. It returns `Error OverCap` if the line's quantity is above the order's cap (checked first), `Error TooManyLines` if the order already has 1000 lines, else the order with `l` in front of its lines and the same cap. Every line of the result, old and new, is within the cap.
- A line's total is exactly qty × price, so at most 10^15. The order's total (`report_total`) is exactly the sum of its line totals, is never negative and is at most 10^15 per line (so it never overflows a 63-bit int).

## Given (nl)
The hidden client relies on these names, exactly (the types, the two measures, the pred, the lemma and the contracts shown):

```
(val max_lines : int 1000)
(type cents {c : int | (and (<= 0 c) (<= c 1000000000))})
(type qty {q : int | (and (<= 1 q) (<= q 1000000))})
(type line (record (sku : string) (qty : qty) (price : cents)))
(type order (record (cap : qty) (lines : (list line))))
(type add_error (| OverCap TooManyLines))
(measure line_total_m ((l : line)) : int (match l ({qty price} (* qty price))))
(measure order_total_m ((ls : (list line))) : int)
(pred capped ((o : order)) (forall ((x : line)) (. o lines) (<= (. x qty) (. o cap))))
(fn empty_order ((cap : qty)) : {o : order | (and (= (. o cap) cap) (= (len (. o lines)) 0) (capped o))} ...)
(fn add_line ((o : {o : order | (and (capped o) (<= (len (. o lines)) max_lines))}) (l : line))
  : (result {r : order | (and (capped r) (= (. r cap) (. o cap))
                              (= (len (. r lines)) (+ 1 (len (. o lines)))) (<= (len (. r lines)) max_lines))}
            add_error) ...)
(lemma total_eq ((l : (list line)))
  (ensures (= (order_total_m l) (sum ((x : line)) l (line_total_m x))))
  (ensures (<= 0 (order_total_m l)))
  ...)
(fn report_total ((o : {o : order | (<= (len (. o lines)) max_lines)}))
  : {r : int | (and (= r (sum ((x : line)) (. o lines) (line_total_m x))) (<= 0 r))} ...)
```

`order_total_m` is declared without a body: write its body, the sum of `line_total_m` over `ls`. It is at most 10^15 per line: `(<= (order_total_m ls) (* 1000000000000000 (len ls)))`.

The harness checks your contracts with `nl check --strict`; a hidden client file calls your functions under your stated contracts and must prove its own, so state the invariants, do not only test them. Names starting `hidden_proof_` are reserved for the hidden client.

## Given (OCaml)
The hidden tests rely on these names, exactly:

```
type cents = int                       (* 0 .. 1_000_000_000 *)
type qty = int                         (* 1 .. 1_000_000 *)
type line = { sku : string; qty : qty; price : cents }
type order = { cap : qty; lines : line list }   (* every line's qty <= cap; at most 1000 lines *)
type add_error = OverCap | TooManyLines
val empty_order : qty -> order
val add_line : order -> line -> (order, add_error) result
val report_total : order -> int
```
