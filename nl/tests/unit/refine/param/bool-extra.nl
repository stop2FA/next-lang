(measure all_sign ((l : (list int)) (pos : bool)) : bool
  (match l ([] true) ((:: h t) (and (if pos (> h 0) (<= h 0)) (all_sign t pos)))))

(fn pos2 ((a : {a : int | (> a 0)}) (b : {b : int | (> b 0)})) : (list int)
  (ensures (all_sign result true))
  [a b])

(fn neg1 ((a : {a : int | (> a 0)})) : (list int)
  (ensures (all_sign result false))
  [a])
