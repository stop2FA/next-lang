(type nat {v : int | (<= 0 v)})
(fn mk ((u : unit)) : (option (-> (x : int) nat)) (Some (lambda ((x : int)) -1)))
