(type line (record (qty : {q : int | (and (<= 0 q) (<= q 1000))})))

(measure qty_m ((ls : (list line))) : int
  (match ls
    ([] 0)
    ((:: l t) (+ (. l qty) (qty_m t)))))

(fn count ((ls : (list line))) : int
  (ensures (= result (len ls)))
  (match ls
    ([] 0)
    ((:: _ t) (+ 1 (count t)))))

(module Caps
  (sig
    (val cap : int))
  (val cap : int 10))

(sig BOUND
  (val bound : int))

(functor Use ((B : BOUND))
  (fn at ((n : int)) : int
    (+ n 0)))

(module Impl
  (val bound : int 3))

(module U (Use Impl))

(fn report ((ls : (list line)) (k : {k : int | (and (>= k 0) (<= k 1000))})) : int
  (match ls
    ([] (+ k Caps.cap))
    ((:: h _) (count ls))))

(test "report" (= (report [] 1) 11))
