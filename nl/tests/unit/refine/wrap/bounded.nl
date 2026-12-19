(type line (record (qty : {q : int | (> q 0)}) (unit_price : {p : int | (and (>= p 0) (<= p 1000000000))})))
(measure subtotal ((ls : (list line))) : int (match ls ([] 0) ((:: l t) (+ (. l unit_price) (subtotal t)))))
(measure sum ((ls : (list int))) : int (match ls ([] 0) ((:: h t) (+ h (sum t)))))
(fn total ((ls : (list line))) : int
  (requires (<= (len ls) 1000000))
  (ensures (and (= result (subtotal ls)) (<= result (* 1000000000 (len ls)))))
  (match ls ([] 0) ((:: l t) (+ (. l unit_price) (total t)))))
(fn total_nonneg ((ls : (list line))) : {r : int | (and (>= r 0) (<= r (* 1000000000 (len ls))))}
  (requires (<= (len ls) 1000000))
  (match ls ([] 0) ((:: l t) (+ (. l unit_price) (total_nonneg t)))))
(fn d ((ls : (list {x : int | (and (>= x 0) (<= x 1000000000))}))) : {r : int | (and (>= r 0) (<= r (len ls)))}
  (requires (<= (len ls) 1000000))
  (match ls ([] 0) ((:: h t) (+ 1 (d t)))))
(fn e ((ls : (list {x : int | (and (>= x 0) (<= x 1000000000))}))) : int
  (requires (<= (len ls) 1000000))
  (ensures (and (= result (sum ls)) (<= result (* 1000000000 (len ls)))))
  (match ls ([] 0) ((:: h t) (+ h (e t)))))
