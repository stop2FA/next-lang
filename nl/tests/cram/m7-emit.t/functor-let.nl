(functor F ((X : (sig (type (expr a) (gadt (Int ((n : int)) (expr int)) (Bool ((b : bool)) (expr bool)))) (val zero : (expr int)))))
  (fn ev ((e : (X.expr a))) : a
    (let ((r (: (match e ((X.Int n) n) ((X.Bool b) b)) a))) r))
  (fn wild ((e : (X.expr a))) : int (match e (_ 0)))
  (fn z ((u : int)) : int (+ (ev X.zero) (wild X.zero))))

(module Y (type (expr a) (gadt (Int ((n : int)) (expr int)) (Bool ((b : bool)) (expr bool)))) (val zero : (expr int) (Int 0)))

(module Z (F Y))

(val r : int (Z.z 1))
