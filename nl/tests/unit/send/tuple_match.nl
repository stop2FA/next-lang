(fn go ((pool : Par.pool) (js : (tuple (sendable (-> unit int)) int))) : int
  (match js
    ((tuple j _) (Par.join pool (Par.spawn pool j)))))
