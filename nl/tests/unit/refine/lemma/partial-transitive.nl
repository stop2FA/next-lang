(fn spin ((x : int)) : {r : int | false} (partial "diverges") (spin x))
(fn mid ((x : int)) : {r : int | false} (spin x))
(lemma bad ((n : int)) (ensures false) (let ((k (mid n))) ()))
(fn boom ((n : int)) : {r : int | (= r 1)} (do (bad n) 0))
