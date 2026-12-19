(measure all_le ((l : (list int)) (k : int)) : bool
  (match l ([] true) ((:: h t) (and (<= h k) (all_le t k)))))

(type order (record (lines : (list int)) (cap : int)))

(measure within ((o : order) (slack : int)) : bool
  (match o ({lines cap} (all_le lines (+ cap slack)))))

(fn ok ((o : {o : order | (all_le (. o lines) (. o cap))})) : bool
  (ensures (within o 0))
  true)

(fn tight ((o : {o : order | (all_le (. o lines) (. o cap))})) : bool
  (ensures (within o -1))
  true)
