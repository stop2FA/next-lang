(type nat {v : int | (<= 0 v)})
(module C
  (sig
    (type t)
    (measure q ((c : t)) : int)
    (invariant ((c : t)) (<= 0 (q c)))
    (val make : (-> (u : unit) (tuple t int))))
  (type t (record (left : int)))
  (measure q ((c : t)) : int (match c ({left} left)))
  (fn make ((u : unit)) : (tuple t int) (tuple {left -1} 5)))
