(module M
  (sig
    (type t)
    (measure v ((x : t)) : int)
    (invariant ((x : t)) (>= (v x) 0))
    (val mk : (-> int (result t (| Neg)))))
  (type t (record (n : int)))
  (measure v ((x : t)) : int (match x ({n} n)))
  (fn mk ((n : int)) : (result t (| Neg))
    (if (< n 0) (fail Neg) (Ok {n n})))
  (fn bad () : (result int (| Neg)) (fail Neg 1)))
