(fn f ((pool : Par.pool) (m : (mutex int))) : int
  (Mutex.with_lock m
    (lambda (n)
      (let ((p (Par.spawn pool (lambda ((u : unit)) 1))))
        n))))
