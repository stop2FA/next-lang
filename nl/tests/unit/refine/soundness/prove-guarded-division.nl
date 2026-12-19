(fn q ((x : int) (y : int)) : int (if (and (<> y 0) (> x 0)) (/ x y) 0))
(fn q2 ((x : int) (y : int)) : int (if (or (= y 0) (< x 0)) 0 (/ x y)))
