(module M (sig (val h : (-> (u : unit) int))) (fn f ((x : int)) : {r : int | (> r 0)} 1) (fn h ((u : unit)) : int (/ 10 (f 1))))
