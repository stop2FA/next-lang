(type nat {v : int | (<= 0 v)})
(fn app ((g : (-> (x : int) nat))) : nat (g 0))
(fn f ((u : unit)) : nat (let ((k (lambda ((x : int)) -1))) (app k)))
