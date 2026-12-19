(type (expr a)
  (gadt
    (Int ((n : int)) (expr int))
    (Bool ((b : bool)) (expr bool))
    (Pair ((l : (expr a)) (r : (expr b))) (expr (tuple a b)))))

(fn f ((e : (expr a)) (x : a)) : a
  (let ((r (match e ((Int n) x) ((Bool b) x) ((Pair _ _) x)))) r))
(fn g ((e : (expr a)) (x : a)) : a
  (let ((r (match e ((Int n) n) ((Bool b) x) ((Pair _ _) x)))) r))
