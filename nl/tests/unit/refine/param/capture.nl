(measure all_le ((l : (list int)) (h : int)) : bool
  (match l ([] true) ((:: x t) (and (<= x h) (all_le t h)))))

(measure has_le ((l : (list int)) (h : int)) : bool
  (match l ([] false) ((:: h t) (<= h 100))))

(fn two ((t : int) (x : int)) : (list int)
  (requires (and (<= t x) (<= t 100)))
  (ensures (and (all_le result x) (has_le result 0)))
  [t])

(fn bad ((x : int) (t : int)) : (list int)
  (requires (> x t))
  (ensures (all_le result t))
  [x])
