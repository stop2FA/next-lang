(measure sm ((l : (list int))) : int (match l ([] 0) ((:: h t) (+ h (sm t)))))
(fn f ((l : (list int))) : {r : int | (>= r 0)} (sm l))
