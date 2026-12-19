(defmacro twice
  :usage "(twice f x)"
  ((_ f x) (f (f x))))
(sig NUM (type t) (val zero : t))
(module IntNum (type t int) (val zero : int 0))
(fn inc ((x : int)) : int (+ x 1))
(val four : int (twice inc 2))
