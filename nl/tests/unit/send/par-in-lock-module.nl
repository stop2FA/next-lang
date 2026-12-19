(module M
  (fn h ((pool : Par.pool)) : int (Par.join pool (Par.spawn pool (lambda ((u : unit)) 1))))
  (fn f ((pool : Par.pool) (m : (mutex int))) : int
    (Mutex.with_lock m (lambda (n) (+ n (h pool))))))
