(lemma pos_succ ((n : int))
  (requires (>= n 0))
  (ensures (> (+ n 1) 0))
  ())

(fn f ((n : {n : int | (and (>= n 0) (< n 100))})) : int
  (do (pos_succ (+ n 1)) n))
