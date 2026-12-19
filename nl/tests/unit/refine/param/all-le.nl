(measure all_le ((l : (list int)) (k : int)) : bool
  (match l ([] true) ((:: h t) (and (<= h k) (all_le t k)))))

(fn f ((l : {l : (list int) | (all_le l 10)})) : {b : bool | b}
  (match l ([] true) ((:: h t) (<= h 10))))
