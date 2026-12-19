(fn f ((pool : Par.pool) (m : (mutex int))) : int
  (let ((wl Mutex.with_lock))
    (wl m (lambda (n) (Par.join pool (Par.spawn pool (lambda ((u : unit)) n)))))))
