(fn g ((x : int)) : int (requires (> x 0)) (/ 10 x))
(fn h ((u : unit)) : int (g 0))
