(type nat {v : int | (<= 0 v)})
(fn app ((g : (-> (x : int) nat))) : nat (g 0))
(fn f ((u : unit)) : int (app (lambda ((x : int)) (- x 1))))
