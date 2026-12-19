(fn f ((x : (ref int)) (y : (ref int))) : int
  (if (= x y)
    (do (set! x (+ (deref x) 1))
        (if (= x y) 0 (/ 10 0)))
    0))
