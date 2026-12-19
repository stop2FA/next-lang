(type (expr a)
  (gadt
    (Int ((n : int)) (expr int))
    (Bool ((b : bool)) (expr bool))
    (Pair ((l : (expr a)) (r : (expr b))) (expr (tuple a b)))))

(type (e2 a) (gadt (I1 ((n : int)) (e2 int)) (I2 ((n : int)) (e2 int)) (S ((s : string)) (e2 string))))
(fn f ((e : (e2 a)) (x : a)) : int
  (match e
    ((or (I1 _) (I2 _)) (+ x 1))
    ((S _) 0)))
(fn g ((e : (e2 a)) (x : a)) : int
  (match e
    ((or (I1 n) (I2 n)) (when (> n 0)) (+ 1 n))
    (_ 0)))
(fn h ((e : (expr a))) : int
  (match e
    ((or (Bool _) (Pair _ _)) 0)
    ((Int n) n)))
(fn k ((xs : (list int))) : int (match xs ((or [] [_]) 0) (_ 1)))
