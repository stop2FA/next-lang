(module M (sig (val f : (-> int int)) (val g : (-> int int)))
  (fn f ((x : int)) : int x)
  (fn g ((x : int)) : int (M.f x)))
