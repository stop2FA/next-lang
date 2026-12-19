(fn f ((n : {n : int | (>= n 0)})) : int (do (l n) n))
(val v : int 3)
(lemma l ((n : {n : int | (>= n 0)})) (ensures (>= n 0)) (let ((k (g n))) ()))
(fn g ((n : int)) : int n)
