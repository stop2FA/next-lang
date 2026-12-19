(type (expr a)
  (gadt
    (Int ((n : int)) (expr int))
    (Bool ((b : bool)) (expr bool))
    (Pair ((l : (expr a)) (r : (expr b))) (expr (tuple a b)))))

(fn f ((e : (expr a))) : int
  (letrec ((go ((x : (expr a))) (match x ((Int n) n) ((Bool _) 0) ((Pair _ _) 1))))
    (go e)))
(fn g ((e : (expr a))) : int
  (let ((h (lambda ((x : (expr a))) (match x ((Int n) n) ((Bool _) 0) ((Pair _ _) 1)))))
    (h e)))
(fn m ((es : (list (expr a)))) : (list int)
  (List.map (lambda ((x : (expr a))) (match x ((Int n) n) ((Bool _) 0) ((Pair _ _) 1))) es))
(fn ev ((e : (expr a))) : int (match e ((Int n) n) ((Bool _) 0) ((Pair _ _) 2)))
(fn ev2 ((e : (expr a))) : int (let ((k (lambda ((x : (expr a))) (ev x)))) (k e)))
