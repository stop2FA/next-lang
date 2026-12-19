(type nat {v : int | (<= 0 v)})
(fn app ((g : (-> (x : int) nat))) : nat (g 0))
(fn bad ((x : int)) : int -1)
(fn f ((u : unit)) : nat (app bad))
