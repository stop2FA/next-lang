(fn half ((n : {x : int | (and (<= 0 x) (<= x 1000))})) : {r : int | (and (<= 0 r) (<= r 500))} (/ n 2))
