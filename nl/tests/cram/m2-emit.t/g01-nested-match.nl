(type t (| (P int) (Q int)))

(fn f ((a : t) (b : (option int))) : int
  (match a
    ((P n) (match b ((Some m) (+ n m)) (None n)))
    ((Q n) (neg n))))
