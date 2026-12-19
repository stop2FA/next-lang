(measure first_le ((l : (list int)) (h : int)) : bool
  (match l ([] true) ((:: h t) (<= h 100))))

(fn ok () : (list int)
  (ensures (first_le result 500))
  [50])

(fn bad () : (list int)
  (ensures (first_le result 5))
  [200])
