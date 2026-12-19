(module C
  (sig (type t)
    (measure q ((c : t)) : int)
    (val get : (-> (c : t) int)))
  (type t (record (left : int)))
  (measure q ((c : t)) : int (match c ({left} left)))
  (fn get ((c : t)) : int (. c left)))
(fn f ((c : C.t)) : {r : int | (= r (C.q c))} (C.get c))
