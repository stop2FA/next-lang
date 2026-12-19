(fn spin2 ((x : int)) : int (partial "diverges") (spin2 x))
(val gfs : (list (-> int int)) [spin2])
(fn mk ((n : int)) : (list (-> int int)) gfs)
(lemma bad ((n : int)) (ensures true) (let ((k (List.fold_right Option.map (mk n) (Some 0)))) ()))
