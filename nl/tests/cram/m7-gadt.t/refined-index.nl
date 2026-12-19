(type z (| Z))
(type (vec n a) (gadt (Nil () (vec {k : int | (= k 0)} a))))
