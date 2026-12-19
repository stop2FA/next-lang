(fn peek ((pool : Par.pool) (r : (ref int))) : (Par.promise int)
  (let ((y (unsafe_sendable r "r is written only before the spawn")))
    (Par.spawn pool (lambda ((u : unit)) (deref y)))))
