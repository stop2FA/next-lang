(val k : int 1)
(module M
  (val k : int -5))
(defmacro mk :usage "(mk name rq en res x)"
  ((_ name rq en res x) (fn name ((x : int)) : int (rq (> x k)) (en (> res 0)) x)))
(mk g1 requires ensures result x)
(open M)
(mk g2 requires ensures result x)
