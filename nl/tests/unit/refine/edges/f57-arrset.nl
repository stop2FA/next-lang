(type nat {v : int | (<= 0 v)})
(fn f ((a : (array nat))) : unit (if (> (Array.length a) 0) (Array.set! a 0 -1) ()))
