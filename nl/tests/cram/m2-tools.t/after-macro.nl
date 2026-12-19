(defmacro twice
  :usage "(twice f x)"
  ((_ f x) (f (f x))))

(fn inc ((n : int)) : int (+ n 1))
