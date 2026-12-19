(fn f ((l : (list int))) : int
  (match l
    ([] 0)
    ((:: h t) (match t ([] (/ 1 (List.length t))) ((:: h t) 1)))))
