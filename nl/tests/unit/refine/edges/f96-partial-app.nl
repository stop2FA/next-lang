(fn d ((a : int) (x : {x : int | (<> x 0)})) : int (/ a x))
(fn f ((u : unit)) : int (let ((g (d 10))) (g 0)))
