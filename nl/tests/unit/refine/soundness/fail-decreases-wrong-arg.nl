(fn d ((n : int) (m : int)) : int
  (requires (>= n 0))
  (decreases n)
  (if (= n 0) 0 (d m (- n 1))))
