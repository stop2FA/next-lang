(type nat {v : int | (<= 0 v)})
(fn f ((r : (ref nat))) : unit (set! r -1))
