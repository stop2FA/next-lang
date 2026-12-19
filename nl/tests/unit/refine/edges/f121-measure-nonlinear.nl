(measure m ((l : (list int))) : int (match l ([] 0) ((:: h t) (* h h))))
(fn f ((l : (list int))) : int (m l))
