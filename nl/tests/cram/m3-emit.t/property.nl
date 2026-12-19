(type point (record (x : int) (y : int)) (derive gen sexp))

(property "small ints are non-negative" ((n Gen.small-int))
  (>= n 0))

(property "three arguments" ((a Gen.small-int) (b Gen.bool) (p gen-point))
  (or b (>= (+ a (. p x)) 0)))
