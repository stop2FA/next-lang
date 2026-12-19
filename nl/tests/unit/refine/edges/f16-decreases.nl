(fn f ((n : int)) : int (decreases n) (if (= n 0) 0 (f (- n 1))))
