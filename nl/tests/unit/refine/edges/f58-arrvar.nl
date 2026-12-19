(type nat {v : int | (<= 0 v)})
(fn g ((a : (array nat))) : nat (if (> (Array.length a) 0) (Array.get! a 0) 0))
(fn f ((a : (array int))) : nat (g a))
