(type line (record (qty : {q : int | (and (> q 0) (<= q 1000000))}) (unit_price : {p : int | (and (>= p 0) (<= p 1000000000))})))
(measure line_total ((l : line)) : int (match l ({qty unit_price} (* qty unit_price))))
(measure order_total ((ls : (list line))) : int (match ls ([] 0) ((:: l t) (+ (line_total l) (order_total t)))))
(fn prod_nonneg ((l : line)) : {r : int | (>= r 0)} (* (. l qty) (. l unit_price)))
(fn amount ((l : line)) : int (ensures (= result (line_total l))) (* (. l qty) (. l unit_price)))
(fn total ((ls : (list line))) : int
  (requires (<= (len ls) 1000))
  (ensures (and (= result (order_total ls)) (<= 0 result) (<= result (* 1000000000000000 (len ls)))))
  (match ls ([] 0) ((:: l t) (+ (amount l) (total t)))))
