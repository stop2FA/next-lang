(fn g ((n : int)) : int (+ n 1))
(fn f ((n : {n : int | (>= n 0)})) : int (decreases (+ (* 3 n) 2)) (do (l n) (g n)))
(lemma l ((n : {n : int | (>= n 0)})) (decreases (+ (* 3 n) 1)) (ensures (>= n 0)) (let ((k (h n))) ()))
(fn h ((n : {n : int | (>= n 0)})) : int (decreases (* 3 n)) (if (> n 0) (f (- n 1)) 0))
