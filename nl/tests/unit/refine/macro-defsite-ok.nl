(val k : int -5)
(module M (sig (macro mk) (val n : int))
  (val k : int 1)
  (val n : int 1)
  (defmacro mk :usage "(mk name rq en res x)"
    ((_ name rq en res x) (fn name ((x : int)) : int (rq (> x k)) (en (> res 0)) x))))
(M.mk g1 requires ensures result x)
