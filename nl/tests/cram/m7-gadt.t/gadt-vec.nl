(type z
  (| Z))

(type (s n)
  (| (S n)))

(type (vec n a)
  (gadt (Nil () (vec z a))
    (Cons ((x : a) (xs : (vec n a))) (vec (s n) a))))

(fn head ((v : (vec (s n) a))) : a
  (match v
    ((Cons x xs) x)))

(fn tail ((v : (vec (s n) a))) : (vec n a)
  (match v
    ((Cons x xs) xs)))

(fn map ((f : (-> a b)) (v : (vec n a))) : (vec n b)
  (match v
    (Nil Nil)
    ((Cons x xs) (Cons (f x) (map f xs)))))

(fn zip ((u : (vec n a)) (v : (vec n b))) : (vec n (tuple a b))
  (match (tuple u v)
    ((tuple Nil Nil) Nil)
    ((tuple (Cons x xs) (Cons y ys)) (Cons (tuple x y) (zip xs ys)))))

(fn to-list ((v : (vec n a))) : (list a)
  (match v
    (Nil [])
    ((Cons x xs) (:: x (to-list xs)))))

(fn three ((u : unit)) : (vec (s (s (s z))) int)
  (Cons 1 (Cons 2 (Cons 3 Nil))))

(test "head" (= (head (three ())) 1))

(test "tail" (= (to-list (tail (three ()))) [2 3]))

(test "to-list" (= (to-list (three ())) [1 2 3]))

(test "map" (= (to-list (map (lambda ((x : int)) (* x 10)) (three ()))) [10 20 30]))

(test "zip"
  (= (to-list (zip (three ()) (map (lambda ((x : int)) (+ x 1)) (three ()))))
    [(tuple 1 2) (tuple 2 3) (tuple 3 4)]))

(fn main ((env : Eio.env)) : unit
  (Eio.Flow.copy_string
    (String.concat "\n"
      [(String.concat " "
         (List.map (lambda ((p : (tuple int int))) (match p ((tuple a b) (Int.to_string (+ a b)))))
           (to-list (zip (three ()) (map (lambda ((x : int)) (* x x)) (three ()))))))
       (Int.to_string (head (three ())))
       ""])
    (Eio.Stdenv.stdout env)))
