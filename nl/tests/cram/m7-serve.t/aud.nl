(fn spin ((n : int)) : int
  (partial "event loop")
  (spin n))

(fn scale ((n : int)) : int
  (do (assume (> n 0)) (/ 100 n)))

(fn peek ((pool : Par.pool) (r : (ref int))) : (Par.promise int)
  (let ((y (unsafe_sendable r "r is written only before the spawn")))
    (Par.spawn pool (lambda ((u : unit)) (deref y)))))
