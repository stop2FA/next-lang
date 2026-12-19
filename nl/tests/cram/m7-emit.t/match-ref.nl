(type (expr a)
  (gadt
    (Int ((n : int)) (expr int))
    (Bool ((b : bool)) (expr bool))
    (Pair ((l : (expr a)) (r : (expr b))) (expr (tuple a b)))))

(fn f ((e : (expr a)) (x : a)) : int
  (match (ref [])
    (r (do (match e ((Int n) (do (set! r [n]) (set! r [x]) ())) (_ ())) 0))))
