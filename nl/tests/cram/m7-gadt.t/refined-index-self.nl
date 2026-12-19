(type z (| Z)) (type (s n) (| (S n))) (type (vec n a) (gadt (Nil () (vec z a)) (Cons ((x : a) (xs : (vec {k : int | (= k 0)} a))) (vec (s n) a))))
