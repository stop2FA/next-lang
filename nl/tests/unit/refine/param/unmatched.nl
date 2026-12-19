(measure all_le ((l : (list int)) (k : int)) : bool
  (match l ([] true) ((:: h t) (and (<= h k) (all_le t k)))))

(fn widen ((ls : (list int)) (k : int)) : bool
  (requires (<= k 10))
  (ensures (all_le ls 10))
  true)
