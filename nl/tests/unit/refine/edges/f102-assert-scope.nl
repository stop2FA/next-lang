(fn f ((x : int)) : int (+ (if (> x 0) (do (assert (> x 0)) 1) 2) (/ 10 x)))
