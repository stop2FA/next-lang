(measure foo ((l : (list int))) : int (match l ([] -1) ((:: h t) (+ 1 (foo t)))))
(fn f ((l : (list int))) : {r : int | (>= r 0)} (foo l))
