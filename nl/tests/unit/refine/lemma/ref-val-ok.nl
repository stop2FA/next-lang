(val limit : int 10)
(val names : (list int) [1 2 3])
(lemma under ((n : {n : int | (< n 10)})) (ensures (< n limit)) (let ((k (List.length names))) ()))
(fn g ((n : {n : int | (< n 10)})) : int (do (under n) n))
