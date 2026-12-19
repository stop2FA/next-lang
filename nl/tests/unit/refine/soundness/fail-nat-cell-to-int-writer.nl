(type nat {v : int | (<= 0 v)})
(fn clobber ((r : (ref int))) : unit (set! r -1))
(fn f ((r : (ref nat))) : unit (clobber r))
