(fn f ((a : int) (b : int) (c : {z : int | (>= z 2305843009213693952)})) : int (requires (> (* a b) (+ c c))) (ensures false) (* a b))
(fn g ((a : {x : int | (>= x 4294967296)}) (b : {y : int | (>= y 4294967296)})) : int (ensures false) (* a b))
