(fn f ((c : bool) (x : int)) : int
  (let ((y (if c (let ((h 5)) (do (assert (= h 5)) h)) 0)))
    (let ((h x)) (/ 10 h))))
