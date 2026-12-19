(module C
  (sig (type t)
    (measure q ((c : t)) : int)
    (invariant ((c : t)) (<= 0 (q c)))
    (val mk : (-> (n : int) t)))
  (type t (record (left : int)))
  (measure q ((c : t)) : int (match c ({left} left)))
  (fn mk ((n : int)) : t {left n}))
