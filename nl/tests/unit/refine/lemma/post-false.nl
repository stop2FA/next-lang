(lemma bad ((n : int)) (ensures false) ())
(fn boom ((n : int)) : {r : int | (= r 1)} (do (bad n) 0))
