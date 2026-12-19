(module M
  (sig (val f : (-> (x : int) int)))
  (fn f ((x : {x : int | (<> x 0)})) : int (/ 10 x)))
(fn g ((u : unit)) : int (M.f 0))
