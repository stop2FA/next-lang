(fn f ((pool : Par.pool) (m : (mutex int)) (p : (Par.promise int))) : int
  (let ((g (lambda ((u : unit)) (Par.join pool p))))
    (Mutex.with_lock m (lambda (n) (+ n (g ()))))))
