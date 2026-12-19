(type z (| Z)) (type (s n) (| (S n))) (type (vec n a) (gadt (Nil () (vec z a)) (Cons ((x : a) (xs : (vec n a))) (vec (s n) a))))
(fn f ((v : (vec n a))) : int (let ((t (match v ((Cons _ xs) xs) (Nil Nil)))) 0))
