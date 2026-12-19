(fn racy ((pool : Par.pool)) : int
  (let ((total (ref 0)))
    (parallel pool
      (a (set! total (+ (deref total) 1)))
      (b (set! total (+ (deref total) 1)))
      (deref total))))
