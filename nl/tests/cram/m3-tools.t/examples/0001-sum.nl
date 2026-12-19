(fn sum ((l : (list int))) : int
  (match l
    ([] 0)
    ((:: h t) (+ h (sum t)))))
