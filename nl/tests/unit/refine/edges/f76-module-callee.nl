(module M (sig (val f : (-> (x : int) int))) (fn f ((x : int)) : {r : int | (> r 0)} 1))
(fn h ((u : unit)) : int (/ 10 (M.f 1)))
