(val k : int -5)
(module M
  (val k : int 1))
(defmacro dup :usage "(dup a b rq en res x p)"
  ((_ a b rq en res x p) (splice (fn a ((x : int)) : int (rq (> x p)) (en (> res 0)) x) (open M) (fn b ((x : int)) : int (rq (> x p)) (en (> res 0)) x))))
(dup g1 g2 requires ensures result x k)
