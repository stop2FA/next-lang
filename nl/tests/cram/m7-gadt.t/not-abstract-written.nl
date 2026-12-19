(type (expr a)
  (gadt
    (Int ((n : int)) (expr int))
    (Bool ((b : bool)) (expr bool))
    (Pair ((l : (expr a)) (r : (expr b))) (expr (tuple a b)))))

(fn f ((u : unit)) : int
  (letrec ((go ((x : (expr c))) (match x ((Int n) n) ((Bool _) 0) ((Pair _ _) 1))))
    (go (Int 3))))
