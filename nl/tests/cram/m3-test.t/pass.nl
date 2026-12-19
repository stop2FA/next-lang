(fn double ((n : int)) : int (* n 2))

(test "double of two" (= (double 2) 4))

(test "double of zero" (= (double 0) 0))

(property "double of a small int is non-negative" ((x Gen.small-int))
  (>= (double x) 0))
