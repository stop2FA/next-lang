(fn swap ((p : (tuple a b))) : (tuple b a)
  (match p ((tuple x y) (tuple y x))))

(val limit : int 3)

(fn sum-to ((xs : (list int))) : int
  (let ((n (List.length xs))
        (total (List.fold_left + 0 xs)))
    (if (> n limit) 0 total)))
