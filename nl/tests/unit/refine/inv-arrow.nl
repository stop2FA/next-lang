(type nat {v : int | (<= 0 v)})
(module C
  (sig
    (type t)
    (measure q ((c : t)) : int)
    (invariant ((c : t)) (<= 0 (q c)))
    (val app : (-> (k : (-> (c : t) int)) int)))
  (type t (record (left : int)))
  (measure q ((c : t)) : int (match c ({left} left)))
  (fn app ((k : (-> t int))) : int (k {left -1})))
