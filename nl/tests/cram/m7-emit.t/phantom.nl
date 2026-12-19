(type (ph x) int)
(type (t a) (gadt (P ((f : int)) (t (ph b)))))
(fn f ((e : (t a))) : int (match e ((P n) n)))
(val v : int (f (P 3)))
