(fn f ((o : (option int)) (x : int)) : int
  (match o ((Some h) (when (> h 0)) 1) ((Some h) (/ 10 h)) (None 0)))
