(sig Counter
  (type t)
  (val make : (-> int t))
  (val get : (-> t int)))

(type t (record (n : int)))

(fn make ((n : int)) : t {n n})

(fn get ((c : t)) : int (. c n))

(fn hidden ((c : t)) : int (+ (. c n) 1))
