(fn f ((pool : Par.pool) (m : (mutex int))) : int
  (Mutex.with_lock m (lambda (n) (parallel pool (a (+ n 1)) (b 2) (+ a b)))))
