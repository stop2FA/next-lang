(type small {v : int | (and (<= 0 v) (< v 100))})
(fn mk ((u : unit)) : (option (-> (x : int) small)) (Some (lambda ((x : int)) -1)))
(fn use ((u : unit)) : int (match (mk ()) ((Some g) (/ 10 (+ (g 5) 1))) (None 0)))
(test "t" (= (use ()) 1))
