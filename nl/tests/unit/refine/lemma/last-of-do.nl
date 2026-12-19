(lemma nonneg_sq ((n : int))
  (ensures (>= (* n n) 0))
  ())

(fn f ((n : int)) : unit
  (do (assert true) (nonneg_sq n)))
