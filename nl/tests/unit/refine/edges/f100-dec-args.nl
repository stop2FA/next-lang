(fn f ((n : {n : int | (>= n 0)}) (m : int)) : int (decreases n) (if (= n 0) 0 (let ((n2 (- n 1))) (f m n2))))
