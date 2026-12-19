(fn g ((x : int)) : {r : int | (= r (Int.abs x))} (Int.abs x))
(fn f ((x : int)) : int (/ 10 (+ (g x) 1)))
