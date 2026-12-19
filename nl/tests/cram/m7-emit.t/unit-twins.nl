(type (expr a) (gadt (Int ((n : int)) (expr int)) (Bool ((b : bool)) (expr bool)) (If ((c : (expr bool)) (t : (expr a)) (e : (expr a))) (expr a)) (Add ((l : (expr int)) (r : (expr int))) (expr int)) (Eq ((l : (expr int)) (r : (expr int))) (expr bool))))
(fn eval ((e : (expr a))) : a (match e ((Int n) n) ((Bool b) b) ((If c t f) (if (eval c) (eval t) (eval f))) ((Add l r) (+ (eval l) (eval r))) ((Eq l r) (= (eval l) (eval r)))))
(fn ev2 ((e : (expr a))) : a (let ((g (lambda ((x : (expr a))) (eval x)))) (g e)))
(fn f ((e : (expr a))) : a (match e ((or (Int _) (Add _ _)) 0) ((Bool b) b) ((If _ t _) (f t)) ((Eq _ _) true)))
