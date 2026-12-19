(module M
  (val k : int 1))
(defmacro dup :usage "(dup a b rq en res x p)"
  ((_ a b rq en res x p) (splice (fn b ((x : {x : int | (> x p)})) : int (en (> res 0)) x) (val p : int -5) (open M) (fn a ((x : {x : int | (> x p)})) : int (en (> res 0)) x))))
(dup g1 g2 requires ensures result x k)
