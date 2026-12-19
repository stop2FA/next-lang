(defmacro twice
  :usage "(twice f x)"
  ((_ f x) (f (f x))))
(val v : int "s")
