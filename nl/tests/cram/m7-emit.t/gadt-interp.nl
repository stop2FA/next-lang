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

(fn size ((e : (expr a))) : int
  (match e
    ((Int n) 1)
    ((Bool b) 1)
    ((If c t f) (+ 1 (+ (size c) (+ (size t) (size f)))))
    ((Add l r) (+ 1 (+ (size l) (size r))))
    ((Eq l r) (+ 1 (+ (size l) (size r))))))

(fn eval-int ((e : (expr int))) : int
  (match e
    ((Int n) n)
    ((If c t f) (if (eval c) (eval-int t) (eval-int f)))
    ((Add l r) (+ (eval-int l) (eval-int r)))))

(test "add" (= (eval (Add (Int 2) (Int 3))) 5))

(test "if on eq" (= (eval (If (Eq (Int 1) (Int 1)) (Int 7) (Int 0))) 7))

(test "eq" (eval (Eq (Int 2) (Int 2))))

(test "size" (= (size (Add (Int 2) (Int 3))) 3))

(test "eval-int" (= (eval-int (Add (Int 2) (Int 3))) 5))

(fn main ((env : Eio.env)) : unit
  (Eio.Flow.copy_string
    (String.concat "\n"
      [(Int.to_string (eval (Add (Int 2) (Int 3))))
       (Int.to_string (eval (If (Eq (Int 1) (Int 1)) (Int 7) (Int 0))))
       (Bool.to-string (eval (Eq (Int 2) (Int 2))))
       ""])
    (Eio.Stdenv.stdout env)))
