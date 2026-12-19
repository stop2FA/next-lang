(module C
  (sig (type t (record (left : int)))
    (measure q ((c : t)) : int)
    (invariant ((c : t)) (<= 0 (q c)))
    (val get : (-> (c : t) {r : int | (= r (q c))})))
  (type t (record (left : int)))
  (measure q ((c : t)) : int (match c ({left} left)))
  (fn get ((c : t)) : {r : int | (= r (q c))} (. c left)))
(fn main ((u : unit)) : int (let ((c {left -1})) (/ 10 (+ (C.get c) 1))))
