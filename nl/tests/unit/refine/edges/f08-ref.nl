(fn f ((u : unit)) : int
  (let ((r (ref 1)))
    (do (set! r 0) (/ 10 (deref r)))))
