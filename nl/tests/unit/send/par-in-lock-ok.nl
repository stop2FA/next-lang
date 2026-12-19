(fn f ((pool : Par.pool) (m : (mutex int)) (d : (domain_local int))) : int
  (let ((p (Par.spawn pool (lambda ((u : unit)) 1))))
    (+ (Mutex.with_lock m (lambda (n) (+ n (Par.Dls.get d))))
       (Par.join pool p))))
