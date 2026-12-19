(fn f ((n : {n : int | (>= n 0)})) : int (decreases n) (if (= n 0) 0 (f (- n 1))))
