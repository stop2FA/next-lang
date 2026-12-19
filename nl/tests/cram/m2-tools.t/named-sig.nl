(sig COUNTER
  (type t)
  (val make : (-> int t))
  (val get : (-> t int))
  (macro twice))

(defmacro twice
  :usage "(twice f x)"
  ((_ f x) (f (f x))))


(type t (record (n : int)))


(fn make ((n : int)) : t {n n})

(fn get ((c : t)) : int (. c n))

(fn hidden ((c : t)) : int (+ (. c n) 1))
