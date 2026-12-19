(fn f ((l : (list int))) : (list int)
  (let ((g (lambda ((x : int)) (/ 10 x))))
    (do (g 1) (List.map g l))))
