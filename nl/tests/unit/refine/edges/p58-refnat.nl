(type nat {v : int | (<= 0 v)})
(fn f ((r : (ref nat))) : nat (do (set! r 4) (deref r)))
(fn g ((u : unit)) : nat (f (ref 3)))
