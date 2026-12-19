(type e (| (TooLong {n : int | (> n 18)})))
(fn f ((u : unit)) : e (TooLong 5))
