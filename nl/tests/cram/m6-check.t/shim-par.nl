(import Raw (ocaml "rawpar.nli"))
(fn racy ((pool : Par.pool)) : unit
  (let ((r (ref 0))
        (p (Raw.spawn pool (lambda ((u : unit)) (set! r 1)))))
    (do (set! r 2) (Par.join pool p))))
