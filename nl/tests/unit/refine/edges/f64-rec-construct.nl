(type nat {v : int | (<= 0 v)})
(type acct (record (id : int) (bal : nat)))
(fn f ((u : unit)) : acct {id 1 bal -3})
