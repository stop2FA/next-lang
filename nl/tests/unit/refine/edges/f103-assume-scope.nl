(fn f ((x : int) (c : bool)) : int (+ (if c (do (assume (<> x 0)) 1) 2) (/ 10 x)))
