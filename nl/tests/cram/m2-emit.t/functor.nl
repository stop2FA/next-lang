(module IntOrd (type t int) (fn compare ((a : int) (b : int)) : int (- a b)))

(sig ORD (type t) (val compare : (-> t t int)))

(functor Max ((O : ORD))
  (fn max ((a : O.t) (b : O.t)) : O.t (if (> (O.compare a b) 0) a b)))

(module IntMax (Max IntOrd))

(val m : int (IntMax.max 3 4))
