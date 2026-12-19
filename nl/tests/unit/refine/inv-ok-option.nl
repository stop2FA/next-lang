(type nat {v : int | (<= 0 v)})
(module C
  (sig
    (type t)
    (measure q ((c : t)) : int)
    (invariant ((c : t)) (<= 0 (q c)))
    (val make : (-> (u : unit) (option t))))
  (type t (record (left : int)))
  (measure q ((c : t)) : int (match c ({left} left)))
  (fn make ((u : unit)) : (option t) (Some {left 1})))
