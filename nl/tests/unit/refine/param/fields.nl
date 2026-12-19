(type line (record (qty : {q : int | (> q 0)})))

(measure all_above ((l : (list line)) (k : int)) : bool
  (match l ([] true) ((:: h t) (and (> (. h qty) k) (all_above t k)))))

(fn single ((a : line)) : (list line)
  (ensures (all_above result 0))
  [a])
