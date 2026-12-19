(fn count ((n : int)) : int
  (letrec ((go ((k : int)) (go (+ k 1)))) (go n)))
