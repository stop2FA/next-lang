(fn f ((x : (array int)) (y : (array int))) : int
  (if (and (= x y) (> (Array.length x) 0))
    (do (Array.set! x 0 (+ (Array.get! x 0) 1))
        (if (= x y) 0 (/ 10 0)))
    0))
