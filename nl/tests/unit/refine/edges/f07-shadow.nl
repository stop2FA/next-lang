(fn f ((x : {x : int | (> x 0)})) : {r : int | (> r 0)}
  (let ((x (- x 10))) x))
