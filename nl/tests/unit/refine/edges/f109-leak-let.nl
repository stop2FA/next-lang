(fn f ((x : int)) : int
  (let ((y (let ((h 5)) h)))
    (let ((h x)) (/ 10 h))))
