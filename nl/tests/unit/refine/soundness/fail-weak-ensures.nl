(fn inc ((x : int)) : int (requires (< x 100)) (ensures (> result x)) (+ x 1))
(fn c ((y : int)) : {v : int | (> v (+ y 1))} (requires (< y 50)) (inc y))
