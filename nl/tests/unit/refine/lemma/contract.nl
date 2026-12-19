(lemma pos ((n : int)) (requires (> n 0)) (ensures (> n 0)) ())
(fn h ((n : {n : int | (> n 0)})) : int (requires (do (pos n) true)) n)
(fn k ((n : {n : int | (> n 0)})) : int (do (assert (do (pos n) true)) n))
