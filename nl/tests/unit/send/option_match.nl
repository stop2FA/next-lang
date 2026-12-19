(fn go ((pool : Par.pool) (js : (option (sendable (-> unit int))))) : int
  (match js
    ((Some j) (Par.join pool (Par.spawn pool j)))
    (None 0)))
