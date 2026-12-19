(measure sum-of ((l : (list int))) : int
  (match l ([] 0) ((:: h t) (+ h (sum-of t)))))

(fn total ((xs : (list int))) : int (sum-of xs))
