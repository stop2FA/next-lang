(measure all_le ((l : (list int)) (k : int)) : bool
  (match l ([] true) ((:: h t) (and (<= h k) (all_le t k)))))

(type order (record (lines : (list int)) (cap : int)))

(fn add_line ((o : {o : order | (all_le (. o lines) (. o cap))}) (l : int)) : order
  (requires (<= l (. o cap)))
  (ensures (all_le (. result lines) (. result cap)))
  {o with lines (:: l (. o lines))})
