(type nat {v : int | (<= 0 v)})
(type acct (record (id : int) (bal : nat)))
(fn f ((a : acct)) : acct {a with bal -1})
