(fn client ((n : {x : int | (and (<= 0 x) (<= x 1000))})) : {r : int | (<= r 500)} (half n))
