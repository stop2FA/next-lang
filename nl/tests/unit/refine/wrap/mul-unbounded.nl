(type line (record (qty : {q : int | (> q 0)}) (unit_price : {p : int | (>= p 0)})))
(fn prod_nonneg ((l : line)) : {r : int | (>= r 0)} (* (. l qty) (. l unit_price)))
