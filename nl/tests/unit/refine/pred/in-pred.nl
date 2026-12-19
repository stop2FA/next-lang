(pred pos ((x : int)) (> x 0))
(pred small-pos ((x : int)) (and (pos x) (< x 10)))
(fn f ((n : int)) : int
  (requires (small-pos n))
  (ensures (pos result))
  (+ n 1))
