(fn f ((n : {n : int | (>= n 0)})) : int (decreases n) (if (= n 0) 0 (g n)))
(fn g ((n : {n : int | (>= n 0)})) : int (f n))
(test "loops" (= (f 1) 0))
