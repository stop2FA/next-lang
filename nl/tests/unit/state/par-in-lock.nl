(fn helper ((pool : Par.pool) (p : (Par.promise int))) : int
  (Par.join pool p))
(fn f ((pool : Par.pool) (m : (mutex int)) (p : (Par.promise int))) : int
  (Mutex.with_lock m (lambda (n) (+ n (helper pool p)))))
