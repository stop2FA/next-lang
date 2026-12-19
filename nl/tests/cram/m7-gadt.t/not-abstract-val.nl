(type (expr a) (gadt (Int ((n : int)) (expr int)) (Bool ((b : bool)) (expr bool)) (If ((c : (expr bool)) (t : (expr a)) (e : (expr a))) (expr a)) (Add ((l : (expr int)) (r : (expr int))) (expr int)) (Eq ((l : (expr int)) (r : (expr int))) (expr bool))))
(val ev : (-> (expr a) a) (lambda (e) (match e ((Int n) n) ((Bool b) b) ((If c t f) (unreachable)) ((Add l r) 0) ((Eq l r) false))))
