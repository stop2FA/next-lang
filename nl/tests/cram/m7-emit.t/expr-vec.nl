(type (expr a)
  (gadt (Int ((n : int)) (expr int))
    (Bool ((b : bool)) (expr bool))
    (If ((c : (expr bool)) (t : (expr a)) (e : (expr a))) (expr a))
    (Add ((l : (expr int)) (r : (expr int))) (expr int))
    (Eq ((l : (expr int)) (r : (expr int))) (expr bool))))

(fn eval ((e : (expr a))) : a
  (match e
    ((Int n) n)
    ((Bool b) b)
    ((If c t f) (if (eval c) (eval t) (eval f)))
    ((Add l r) (+ (eval l) (eval r)))
    ((Eq l r) (= (eval l) (eval r)))))

(type z (| Z))

(type (s n) (| (S n)))

(type (vec n a)
  (gadt (Nil () (vec z a))
    (Cons ((x : a) (xs : (vec n a))) (vec (s n) a))))

(fn head ((v : (vec (s n) a))) : a (match v ((Cons x _) x)))

(fn map ((f : (-> a b)) (v : (vec n a))) : (vec n b)
  (match v
    (Nil Nil)
    ((Cons x xs) (Cons (f x) (map f xs)))))

(fn zip ((u : (vec n a)) (v : (vec n b))) : (vec n (tuple a b))
  (match (tuple u v)
    ((tuple Nil Nil) Nil)
    ((tuple (Cons x xs) (Cons y ys)) (Cons (tuple x y) (zip xs ys)))))
