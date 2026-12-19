(measure sum-of ((l : (list int))) : int
  (match l ([] 0) ((:: h t) (+ h (sum-of t)))))

(type (nelist a) {l : (list a) | (> (len l) 0)})

(fn mean ((xs : (nelist int))) : int
  (let ((s (sum-of xs)) (n (List.length xs)))
    (/ s n)))
