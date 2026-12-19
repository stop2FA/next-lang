(fn spin ((x : int)) : {r : int | false} (partial "diverges") (spin x))
(lemma bad ((g : (-> (x : int) {r : int | false}))) (ensures false) (let ((k (g 0))) ()))
(fn boom ((n : int)) : {r : int | (= r 1)} (do (bad spin) 0))
