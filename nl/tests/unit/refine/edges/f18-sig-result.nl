(module M
  (sig (val f : (-> (x : int) {r : int | (> r x)})))
  (fn f ((x : int)) : int x))
