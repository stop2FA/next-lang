(type nat {v : int | (<= 0 v)})
(type h (record (g : (-> (x : int) nat))))
(fn mk ((u : unit)) : h {g (lambda ((x : int)) -1)})
