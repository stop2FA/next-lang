(fn f ((x : {x : int | (and (> x 0) (< x 100))})) : {r : int | (= r x)} (let ((x (+ x 1))) (- x 1)))
