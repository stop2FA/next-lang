(fn f ((o : (option int)) (x : int)) : int
  (let ((y (match o ((Some h) (when (> h 0)) 1) ((Some h) 2) (None 0))))
    (let ((h x)) (/ 10 h))))
