(functor F ((X : (sig (val k : int))))
  (sig (val g : (-> (u : unit) {r : int | (> r 0)})))
  (fn g ((u : unit)) : int X.k))
