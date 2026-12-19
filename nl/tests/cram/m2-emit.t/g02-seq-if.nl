(fn f ((c : bool) (r : (ref int))) : int
  (if c (do (set! r 1) (deref r)) 0))
