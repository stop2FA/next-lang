(fn f ((o : (option int)) (x : int)) : int (let ((y (match o ((Some h) (do (assume (<> x 0)) 1)) (None 0)))) (/ 10 x)))
