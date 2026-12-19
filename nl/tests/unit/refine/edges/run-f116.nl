(measure m ((l : (list int))) : int (match l ([] 0) ((:: h t) (/ 10 h))))
(fn f ((u : unit)) : int (m [0]))
(test "t" (= (f ()) 0))
