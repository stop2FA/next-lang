(type line (record (qty : {q : int | (> q 0)}) (unit_price : {p : int | (>= p 0)})))
(measure subtotal ((ls : (list line))) : int (match ls ([] 0) ((:: l t) (+ (. l unit_price) (subtotal t)))))
(measure sum ((ls : (list int))) : int (match ls ([] 0) ((:: h t) (+ h (sum t)))))
(fn total ((ls : (list line))) : int
  (ensures (= result (subtotal ls)))
  (match ls ([] 0) ((:: l t) (+ (. l unit_price) (total t)))))
(fn total_nonneg ((ls : (list line))) : {r : int | (>= r 0)}
  (match ls ([] 0) ((:: l t) (+ (. l unit_price) (total_nonneg t)))))
(fn d ((ls : (list int))) : {r : int | (>= r 0)}
  (match ls ([] 0) ((:: h t) (+ 1 (d t)))))
(fn e ((ls : (list int))) : int
  (ensures (= result (sum ls)))
  (match ls ([] 0) ((:: h t) (+ h (e t)))))
