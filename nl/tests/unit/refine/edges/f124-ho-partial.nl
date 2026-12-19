(type nat {v : int | (<= 0 v)})
(fn app ((g : (-> (x : int) nat))) : nat (g 0))
(fn bad2 ((a : int) (x : int)) : int a)
(fn f ((u : unit)) : nat (app (bad2 -1)))
