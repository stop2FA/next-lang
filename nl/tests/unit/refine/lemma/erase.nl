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

(lemma qty_sum ((ls : (list line)))
  (ensures (= (qty_m ls) (sum ((x : line)) ls (. x qty))))
  (match ls
    ([] ())
    ((:: h t) (qty_sum t))))

(module Caps
  (sig
    (val cap : int)
    (lemma cap_pos ((k : int)) (requires (>= k 0)) (ensures (>= (+ k cap) 0))))
  (val cap : int 10)
  (lemma cap_pos ((k : int))
    (requires (>= k 0))
    (ensures (>= (+ k cap) 0))
    ()))

(sig BOUND
  (val bound : int)
  (lemma bound_ok ((n : int)) (ensures (= n n))))

(functor Use ((B : BOUND))
  (fn at ((n : int)) : int
    (do (B.bound_ok n) (+ n 0))))

(module Impl
  (val bound : int 3)
  (lemma bound_ok ((n : int)) (ensures (= n n)) ()))

(module U (Use Impl))

(fn report ((ls : (list line)) (k : {k : int | (and (>= k 0) (<= k 1000))})) : int
  (match ls
    ([] (do (Caps.cap_pos k) (+ k Caps.cap)))
    ((:: h _) (do (qty_sum ls) (count ls)))))

(test "report" (= (report [] 1) 11))
