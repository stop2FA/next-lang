(fn g ((x : {x : int | (< x 100)})) : int (ensures (> result x)) (+ x 1))
(fn h ((x : {x : int | (< x 100)})) : int (/ 10 (- (g x) x)))
