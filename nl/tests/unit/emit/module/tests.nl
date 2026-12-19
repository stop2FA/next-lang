(fn twice ((n : int)) : int (* n 2))

(test "twice" (= (twice 2) 4))

(test-io "io" (lambda ((env : Eio.env)) true))

(property "twice is doubling"
  ((x (Gen.int-range -9 9)))
  (= (twice x) (+ x x)))
