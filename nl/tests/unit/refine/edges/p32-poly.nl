(type nat {v : int | (<= 0 v)})
(fn id ((x : a)) : a x)
(fn f ((x : nat)) : nat (id x))
