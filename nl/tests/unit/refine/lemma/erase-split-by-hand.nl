(fn g ((n : int)) : int (+ n 1))
(fn f ((n : {n : int | (>= n 0)})) : int (decreases (+ (* 3 n) 2)) (g n))
(fn h ((n : {n : int | (>= n 0)})) : int (decreases (* 3 n)) (if (> n 0) (f (- n 1)) 0))
