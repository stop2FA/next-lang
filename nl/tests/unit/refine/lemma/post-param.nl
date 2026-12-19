(lemma bad ((n : int)) (ensures (> n 0)) ())
(fn f ((n : int)) : int (do (bad n) n))
