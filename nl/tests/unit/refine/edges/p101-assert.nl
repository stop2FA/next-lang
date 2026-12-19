(fn f ((x : {x : int | (> x 5)})) : int (do (assert (<> x 0)) (/ 10 x)))
