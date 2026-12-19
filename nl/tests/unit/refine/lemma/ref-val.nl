(fn spin2 ((x : int)) : int (partial "diverges") (spin2 x))
(val gfs : (list (-> int int)) [spin2])
(lemma bad ((n : int)) (ensures true) (let ((k (List.fold_right Option.map gfs (Some 0)))) ()))
(fn boom ((n : int)) : int (do (bad n) 0))
