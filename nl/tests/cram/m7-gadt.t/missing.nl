(type (expr a) (gadt (Int ((n : int)) (expr int)) (Bool ((b : bool)) (expr bool)) (If ((c : (expr bool)) (t : (expr a)) (e : (expr a))) (expr a)) (Add ((l : (expr int)) (r : (expr int))) (expr int)) (Eq ((l : (expr int)) (r : (expr int))) (expr bool))))
(fn eval ((e : (expr a))) : a (match e ((Int n) n) ((Bool b) b) ((If c t f) (if (eval c) (eval t) (eval f)))))
