(type nat {v : int | (<= 0 v)})
(fn f ((r : (ref int))) : nat (deref r))
