(type r (record (mutable n : int)))
(fn f ((x : r) (y : r)) : int
  (if (= x y)
    (do (set! (. x n) (+ (. x n) 1))
        (if (= x y) 0 (/ 10 0)))
    0))
