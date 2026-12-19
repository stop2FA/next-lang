(import A (ocaml "cells-bare.nli"))
(fn racy ((pool : Par.pool)) : int
  (let ((a (A.wrap (ref 0))))
    (parallel pool
      (x (let ((r (Atomic.get a))) (set! r 1)))
      (y (let ((r (Atomic.get a))) (set! r 2)))
      1)))
