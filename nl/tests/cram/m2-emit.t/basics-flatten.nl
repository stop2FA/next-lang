(fn flatten ((o : (option (result int string)))) : (result int string)
  (match o
    (None (Error "missing"))
    ((Some (Ok n)) (when (< n 0)) (Error "negative"))
    ((Some (Ok n)) (Ok n))
    ((Some (Error e)) (Error e))))
