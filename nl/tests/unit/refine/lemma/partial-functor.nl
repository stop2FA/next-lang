(val zero : int 0)
(sig GS
  (val g : (-> (x : int) {r : int | false})))
(functor F ((B : GS))
  (lemma bad ((n : int)) (ensures false) (let ((k (B.g n))) ()))
  (fn boom ((n : int)) : {r : int | (= r 1)} (do (bad n) 0)))
(module Impl
  (fn g ((x : int)) : {r : int | false} (partial "diverges") (g x)))
(module U (F Impl))
(fn main ((n : int)) : {r : int | (= r 1)} (U.boom n))
