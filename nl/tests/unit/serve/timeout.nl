(fn f ((x : int) (y : int)) : int (budget 1)
  (if (and (> x 3) (< y (* 2 x)) (> (+ x y) 7)) (/ x (- y (* 2 x))) 0))
