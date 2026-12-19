(fn pick ((i : {j : int | (> j 0)}) (l : (list int)) (o : (option int))) : int
  (let ((n (List.length l))
        (k (match o ((Some v) 1) (None 2))))
    (+ i (+ n k))))
