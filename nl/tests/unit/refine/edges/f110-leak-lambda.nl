(fn f ((x : int) (l : (list int))) : int
  (let ((g (lambda ((h : int)) (if (> h 0) h 1))))
    (let ((h x)) (/ 10 h))))
