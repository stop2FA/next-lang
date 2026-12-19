(val cell : (ref int) (ref 0))
(fn poke ((x : int)) : int (do (set! cell x) x))
(val gfs : (list (-> int int)) [poke])
(lemma bad ((n : int)) (ensures true) (let ((k (List.fold_right Option.map gfs (Some 0)))) ()))
