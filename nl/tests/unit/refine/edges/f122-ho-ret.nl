(type nat {v : int | (<= 0 v)})
(fn mk ((u : unit)) : (-> (x : int) nat) (lambda ((x : int)) (- 0 1)))
