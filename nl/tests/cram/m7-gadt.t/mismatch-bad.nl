(type z (| Z)) (type (s n) (| (S n))) (type (vec n a) (gadt (Nil () (vec z a)) (Cons ((x : a) (xs : (vec n a))) (vec (s n) a))))
(fn bad ((f : (-> a b)) (v : (vec n a))) : (vec n b) (match v (Nil Nil) ((Cons x _) (Cons (f x) Nil))))
