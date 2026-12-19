(fn go ((pool : Par.pool) (js : (list (sendable (-> unit int))))) : int
  (match js
    ([ j ] (Par.join pool (Par.spawn pool j)))
    (_ 0)))
