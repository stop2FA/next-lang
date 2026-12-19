(module C
  (sig (type t)
    (measure q ((c : t)) : int)
    (val get : (-> (c : t) {r : int | (= r (q c))})))
  (type t (record (left : int)))
  (measure q ((c : t)) : int (match c ({left} left)))
  (fn get ((c : t)) : {r : int | (= r (q c))} (. c left)))
(fn f ((c : C.t)) : {r : int | (= r (C.q c))} (C.get c))
