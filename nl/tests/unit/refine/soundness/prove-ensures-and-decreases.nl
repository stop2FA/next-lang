(fn inc ((x : int)) : int (requires (< x 100)) (ensures (> result x)) (+ x 1))
(fn c ((y : int)) : {v : int | (> v y)} (requires (< y 50)) (inc y))
(fn d ((n : int) (m : int)) : int
  (requires (and (>= n 0) (>= m 0)))
  (decreases (+ n m))
  (if (= n 0) 0 (d (- n 1) m)))
