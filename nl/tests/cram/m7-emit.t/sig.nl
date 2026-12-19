(module E
  (sig
    (type (expr a) (gadt (Int ((n : int)) (expr int)) (Neg ((e : (expr int))) (expr int))))
    (val run : (-> (expr int) int)))
  (type (expr a) (gadt (Int ((n : int)) (expr int)) (Neg ((e : (expr int))) (expr int))))
  (fn run ((e : (expr a))) : a (match e ((Int n) n) ((Neg e) (- 0 (run e))))))

(fn client ((e : (E.expr a))) : a (match e ((E.Int n) (+ n 1)) ((E.Neg x) (E.run x))))

(val v : int (client (E.Neg (E.Int 3))))

(module A
  (sig (type (expr a)) (val int : (-> int (expr int))) (val run : (-> (expr int) int)))
  (type (expr a) (gadt (Int ((n : int)) (expr int)) (Neg ((e : (expr int))) (expr int))))
  (fn int ((n : int)) : (expr int) (Int n))
  (fn run ((e : (expr a))) : a (match e ((Int n) n) ((Neg e) (- 0 (run e))))))

(val w : int (A.run (A.int 3)))
