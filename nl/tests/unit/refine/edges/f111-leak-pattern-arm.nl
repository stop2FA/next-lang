(fn f ((l : (list int)) (x : int)) : int
  (match l
    ((:: h t) (match t ((:: h2 _) (when (> h2 0)) 1) (_ (let ((h2 x)) (/ 10 h2)))))
    ([] 0)))
