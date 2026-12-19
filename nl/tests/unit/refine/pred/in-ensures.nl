(pred pos ((x : int)) (> x 0))
(fn inc ((n : int)) : int
  (requires (and (>= n 0) (< n 1000)))
  (ensures (pos result))
  (+ n 1))
