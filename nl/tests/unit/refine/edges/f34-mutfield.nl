(type r (record (mutable n : int)))
(fn f ((x : r)) : int (if (> (. x n) 0) (do (set! (. x n) 0) (/ 10 (. x n))) 0))
