(module N (fn f ((~x : int)) : int (+ x 1)))

(sig S (val f : (-> (~x : int) int)))

(functor F ((X : S))
  (fn g ((~a : int)) : int (X.f a))
  (fn h ((k : int)) : int (g k)))

(module A (F N))

(fn u ((k : int)) : int (A.g k))

(module M (sig (macro twice) (val n : int))
  (fn helper ((~x : int)) : int (* 2 x))
  (val n : int 1)
  (defmacro twice :usage "(twice x)" ((_ x) (helper (helper x)))))

(fn use ((k : int)) : int (M.twice k))
