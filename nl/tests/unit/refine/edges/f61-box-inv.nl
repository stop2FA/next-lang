(type nat {v : int | (<= 0 v)})
(type (cell a) (record (mutable v : a)))
(fn f ((b : (cell nat))) : (cell int) b)
(fn g ((b : (cell nat))) : unit (let ((c (f b))) (set! (. c v) -5)))
