(type nat {v : int | (<= 0 v)})
(fn f ((a : (array nat))) : nat (if (> (Array.length a) 0) (do (Array.set! a 0 3) (Array.get! a 0)) 0))
