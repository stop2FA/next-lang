(measure all_le ((l : (list int)) (k : int)) : bool
  (match l ([] true) ((:: h t) (and (<= h k) (all_le t k)))))

(type order (record (lines : (list int)) (cap : int)))

(fn head_ok ((o : {o : order | (all_le (. o lines) (. o cap))})) : {b : bool | b}
  (let ((ls (. o lines)))
    (match ls ([] true) ((:: h t) (<= h (. o cap))))))
