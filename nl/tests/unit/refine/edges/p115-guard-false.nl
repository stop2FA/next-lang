(fn f ((o : (option int))) : int
  (match o ((Some h) (when (= h 0)) 1) ((Some h) 0) (None 0)))
