(defmacro spin
  :usage "(spin x)"
  ((_ x) (spin x)))

(fn loop-forever () : int
  (spin 1))
