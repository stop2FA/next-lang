(type small {v : int | (and (<= 0 v) (< v 100))})
(fn mk ((u : unit)) : (-> (x : int) small) (lambda ((x : int)) (- 0 1)))
(fn use ((u : unit)) : int (/ 10 (+ ((mk ()) 5) 1)))
(test "t" (= (use ()) 1))
