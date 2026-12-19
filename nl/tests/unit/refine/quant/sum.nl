(type line (record (qty : int (lint-allow unrefined-int "fixture")) (parts : (list int))))
(fn cons_sum ((h : line) (t : (list line))) : {r : (list line) | (= (sum ((x : line)) r (. x qty)) (+ (. h qty) (sum ((x : line)) t (. x qty))))}
  (:: h t))
(fn cons_sum_k ((h : line) (t : (list line)) (k : int)) : {r : (list line) | (= (sum ((x : line)) r (+ (. x qty) k)) (+ (+ (. h qty) k) (sum ((x : line)) t (+ (. x qty) k))))}
  (:: h t))
(fn nonneg ((ls : (list line))) : bool
  (ensures (>= (sum ((x : line)) ls (len (. x parts))) 0))
  true)
