(type nat {v : int | (<= 0 v)})
(fn app ((g : (-> (x : int) int))) : int (g -5))
(fn needs-nat ((x : nat)) : int x)
(fn f ((u : unit)) : int (app needs-nat))
