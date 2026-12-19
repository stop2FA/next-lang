(lemma pos ((n : int)) (requires (> n 0)) (ensures (> n 0)) ())
(fn f ((n : {n : int | (> n 0)})) : int (do (pos n) n))
