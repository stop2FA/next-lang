(measure len2 ((l : (list int))) : int
  (match l ([] 0) ((:: _ t) (+ 1 (len2 l)))))
