(fn go ((pool : Par.pool) (js : (list (sendable (-> unit int))))) : int
  (match js
    ((:: j _) (Par.join pool (Par.spawn pool j)))
    ([] 0)))
