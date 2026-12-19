(type line (record (qty : {q : int | (> q 0)}) (unit_price : {p : int | (and (>= p 0) (<= p 1000000000))})))
(measure subtotal ((ls : (list line))) : int (match ls ([] 0) ((:: l t) (+ (. l unit_price) (subtotal t)))))
(measure sum ((ls : (list int))) : int (match ls ([] 0) ((:: h t) (+ h (sum t)))))
(fn total ((ls : (list line))) : int
  (requires (<= (len ls) 1000000))
  (ensures (and (= result (subtotal ls)) (<= result (* 1000000000 (len ls)))))
  (match ls ([] 0) ((:: l t) (+ (. l unit_price) (total t)))))
(fn e ((ls : (list {x : int | (and (>= x 0) (<= x 1000000000))}))) : int
  (requires (<= (len ls) 1000000))
  (ensures (and (= result (sum ls)) (<= result (* 1000000000 (len ls)))))
  (match ls ([] 0) ((:: h t) (+ h (e t)))))
(fn both ((h : int) (t : (list int))) : {r : (list int) | (= (sum r) (sum ((x : int)) r x))}
  (requires (= (sum t) (sum ((x : int)) t x)))
  (:: h t))
