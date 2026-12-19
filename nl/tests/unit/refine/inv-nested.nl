(type nat {v : int | (<= 0 v)})
(module C
  (sig
    (type t)
    (measure q ((c : t)) : int)
    (invariant ((c : t)) (<= 0 (q c)))
    (val make : (-> (u : unit) (option t)))
    (val get : (-> (c : t) nat)))
  (type t (record (left : int)))
  (measure q ((c : t)) : int (match c ({left} left)))
  (fn make ((u : unit)) : (option t) (Some {left -1}))
  (fn get ((c : t)) : nat (. c left)))
(fn use ((u : unit)) : nat (match (C.make u) ((Some c) (C.get c)) (None 0)))
(fn lie ((u : unit)) : unit (match (C.make u) ((Some c) (assert (>= (C.q c) 0))) (None ())))
