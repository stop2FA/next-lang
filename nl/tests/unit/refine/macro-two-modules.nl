(val k : int 1)
(defmacro mk :usage "(mk name rq en res x)"
  ((_ name rq en res x) (fn name ((x : int)) : int (rq (> x k)) (en (> res 0)) x)))
(module N
  (val k : int -5)
  (mk g2 requires ensures result x))
(mk g1 requires ensures result x)
