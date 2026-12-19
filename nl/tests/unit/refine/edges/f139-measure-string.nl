(measure m ((s : string)) : int (match s ("a" 1) (_ 0)))
(fn f ((s : string)) : {r : int | (= r (m s))} (m s))
