(fn spin ((x : int)) : {r : int | false} (partial "diverges") (spin x))
(type box (record (f : (-> (x : int) {r : int | false}))))
(lemma bad ((b : box)) (ensures false) (let ((k ((. b f) 0))) ()))
(fn boom ((n : int)) : {r : int | (= r 1)} (let ((bx {f spin})) (do (bad bx) 0)))
