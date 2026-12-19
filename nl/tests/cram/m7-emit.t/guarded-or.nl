(type (e2 a) (gadt (I1 ((n : int)) (e2 int)) (I2 ((n : int)) (e2 int)) (S ((s : string)) (e2 string))))

(fn f ((p : (tuple (e2 a) (e2 a))) (x : a)) : int
  (match p
    ((or (tuple (I1 n) _) (tuple _ (I1 n))) (when (> n 0)) (+ 1 n))
    (_ 0)))
(test "or semantics: on (I1 -5, I1 7) the first alternative binds -5, the guard fails, the next clause runs" (= (f (tuple (I1 -5) (I1 7)) 1) 0))
(test "or first" (= (f (tuple (I1 5) (I1 7)) 1) 6))
