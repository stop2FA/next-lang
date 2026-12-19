(import Mq (ocaml "mq.nli"))

(fn pair2 ((~k : int) (z : a)) : (tuple a int) (tuple z k))

(val g : (-> a (tuple a int)) (lambda (z) (pair2 ~k:1 z)))

(fn two-types (()) : int (let (((tuple s _) (g "s")) ((tuple n _) (g 1))) (+ n (String.length s))))

(fn p (()) : (-> (~x : int) (?o : int) int) (Mq.m ~y:1))

(fn p2 (()) : (-> (~x : int) (?o : int) int) (Mq.n ~y:1))

(fn p3 (()) : (-> (~x : int) (?o : int) int) (Mq.r ~y:1))

(fn swap ((l : (list int))) : int
  (letrec ((go ((~a : (list int)) (~b : (list int))) (match a ([] 0) ((:: _ t) (go ~b:t ~a:b)))))
    (go ~a:l ~b:l)))
