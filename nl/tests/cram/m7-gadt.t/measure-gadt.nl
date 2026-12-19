(type (expr a) (gadt (Int ((n : int)) (expr int)) (Bool ((b : bool)) (expr bool)) (If ((c : (expr bool)) (t : (expr a)) (e : (expr a))) (expr a)) (Add ((l : (expr int)) (r : (expr int))) (expr int)) (Eq ((l : (expr int)) (r : (expr int))) (expr bool))))
(measure m ((e : (expr int))) : int (match e ((Int n) n) ((Add l r) 0) ((If c t f) 0)))
