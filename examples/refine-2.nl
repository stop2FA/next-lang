(measure sum-of ((l : (list int))) : int (match l ([] 0) ((:: h t) (+ h (sum-of t)))))

(type (nelist a)
  {l : (list a) | (> (len l) 0)})

(fn mean ((xs : (nelist int))) : int
  (let ((s (sum-of xs))
        (n (List.length xs)))
    (/ s n)))

(test "mean of one element" (= (mean [7]) 7))

(test "mean of several" (= (mean [1 2 3 4 5]) 3))

(test "mean truncates" (= (mean [1 2]) 1))

(test "sum-of runs as a program function" (= (sum-of [1 2 3]) 6))
