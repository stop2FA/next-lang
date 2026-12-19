(fn f ((u : unit)) : int
  (let ((g (lambda ((x : int)) (/ 10 x))))
    (+ (g 1) (g 0))))
