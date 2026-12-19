(fn f ((v : int)) : int v)

(sig ORD (type t) (val compare : (-> t t int)))

(module IntOrd (sig (type t int) (val compare : (-> t t int))) (type t int) (fn compare ((a : int) (b : int)) : int (- a b)))

(functor Max ((O : ORD))
  (fn max ((a : O.t) (b : O.t)) : O.t (if (> (O.compare a b) 0) a b)))

(type point (record (x : int) (y : int)) (derive eq))
