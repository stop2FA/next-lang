(measure sum-of ((l : (list int))) : int (match l ([] 0) ((:: h t) (+ h (sum-of t)))))

(fn mean ((xs : (list int))) : int
  (let ((s (sum-of xs))
        (n (List.length xs)))
    (/ s n)))
