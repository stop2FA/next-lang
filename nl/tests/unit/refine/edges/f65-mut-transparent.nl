(type r (record (mutable n : int)))
(measure q ((x : r)) : int (match x ({n} n)))
(fn f ((x : r)) : int (if (> (q x) 0) (do (set! (. x n) 0) (/ 10 (q x))) 0))
