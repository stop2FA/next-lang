(fn total ((l : (list {x : int | (and (<= 0 x) (<= x 100))}))) : int
  (let ((s (List.fold_left + 0 l)))
    (do (assert (>= s 0)) s)))
