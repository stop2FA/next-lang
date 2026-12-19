(fn f ((x : int)) : int (do (if (= x 0) (todo "z") ()) (/ 10 x)))
(fn g ((x : int)) : int (/ 10 (if (= x 0) (todo "z") 0)))
