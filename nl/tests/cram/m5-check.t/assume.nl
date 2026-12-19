(fn scale ((n : int)) : int
  (do (assume (> n 0)) (/ 100 n)))

(fn loop ((n : int)) : int
  (partial "server")
  (loop n))
