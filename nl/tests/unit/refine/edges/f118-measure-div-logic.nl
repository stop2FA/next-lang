(measure m ((l : (list int))) : int (match l ([] 0) ((:: h t) (/ 10 h))))
(fn g ((u : unit)) : {r : int | (= r 1)} (/ 10 (m [0])))
