(module M
  (sig (val k : {v : int | (> v 0)}))
  (val k : int 0))
(fn f ((u : unit)) : int (/ 10 M.k))
