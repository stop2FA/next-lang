(type posfn (-> (x : int) {r : int | (> r 0)}))
(module M (sig (val f : posfn)) (fn f ((x : int)) : {r : int | (> r 0)} 1))
(fn use ((u : unit)) : int (let ((g M.f)) (/ 10 (g 1))))
(test "t" (= (use ()) 1))
