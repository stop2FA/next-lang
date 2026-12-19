(fn f ((pool : Par.pool) (m : (mutex int))) : int
  (let ((lk (Mutex.with_lock m)))
    (lk (lambda (n) (Par.join pool (Par.spawn pool (lambda ((u : unit)) n)))))))
