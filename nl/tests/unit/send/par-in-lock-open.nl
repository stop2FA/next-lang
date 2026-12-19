(open Par)
(fn f ((pool : Par.pool) (m : (mutex int))) : int
  (Mutex.with_lock m (lambda (n) (join pool (spawn pool (lambda ((u : unit)) n))))))
