(fn g ((u : unit)) : {r : int | (= r -3)} (/ -7 2))
(fn h ((u : unit)) : {r : int | (= r -1)} (mod -7 2))
(fn k ((x : {x : int | (and (<= -100 x) (<= x 100))})) : {r : int | (and (<= -33 r) (<= r 33))} (/ x 3))
