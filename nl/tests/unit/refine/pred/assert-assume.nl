(pred pos ((x : int)) (> x 0))
(fn g ((n : int)) : int
  (requires (and (> n 0) (< n 100)))
  (do (assert (pos (+ n 1))) (assume (pos n)) n))
(fn h ((n : int)) : int
  (requires (< n 100))
  (do (assert (pos n)) n))
