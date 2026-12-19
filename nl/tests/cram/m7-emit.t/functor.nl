(functor F ((X : (sig (type (expr a) (gadt (Int ((n : int)) (expr int)) (Bool ((b : bool)) (expr bool)))) (val zero : (expr int)))))
  (fn ev ((e : (X.expr a))) : a (match e ((X.Int n) n) ((X.Bool b) b)))
  (fn only ((e : (X.expr int))) : int (match e ((X.Int n) n)))
  (fn z ((u : int)) : int (+ (ev X.zero) (only X.zero))))

(module Y (type (expr a) (gadt (Int ((n : int)) (expr int)) (Bool ((b : bool)) (expr bool)))) (val zero : (expr int) (Int 0)))

(module Z (F Y))

(val r : int (Z.z 1))
