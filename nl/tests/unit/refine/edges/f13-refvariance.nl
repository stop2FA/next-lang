(type nat {v : int | (<= 0 v)})
(fn f ((r : (ref nat))) : nat (deref r))
(fn g ((r : (ref int))) : nat (f r))
