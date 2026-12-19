(module M (sig (val f : (-> (x : int) int))) (fn f ((x : int)) : {r : int | (> r 0)} 1))
(open M)
(fn h ((u : unit)) : int (/ 10 (f 1)))
