(fn pos ((x : int)) : int (requires (> x 0)) x)

(test "todo" (= (todo "later") 1))

(property "contract" ((x Gen.int)) (> (pos x) 0))

(property "such-that exhausted" ((x (Gen.such-that (lambda ((x : int)) false) Gen.int))) true)

(property "such-that shrinks" ((x (Gen.such-that (lambda ((x : int)) (> x 1000)) Gen.int))) (< x 2000))
