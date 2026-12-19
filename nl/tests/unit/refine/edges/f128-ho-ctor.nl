(type nat {v : int | (<= 0 v)})
(type w (| (W (-> (x : int) nat))))
(fn mk ((u : unit)) : w (W (lambda ((x : int)) -1)))
