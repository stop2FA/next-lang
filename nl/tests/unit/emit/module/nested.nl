(module M
  (fn twice ((n : int)) : int (* n 2))
  (test "twice" (= (twice 2) 4))
  (property "twice is doubling"
    ((x (Gen.int-range -9 9)))
    (= (twice x) (+ x x))))

(functor F ((X : (sig (val k : int))))
  (val k2 : int (* X.k 2))
  (test "k2" (= k2 k2)))
