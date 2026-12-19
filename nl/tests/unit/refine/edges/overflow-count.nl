(measure m ((l : (list int))) : int (match l ([] 0) ((:: h t) (+ h (m t)))))
(fn f ((x : {x : int | (> x 0)})) : {r : int | (> r 0)} (m [x 4611686018427387903]))
