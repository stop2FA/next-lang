(fn spin2 ((x : int)) : int (partial "diverges") (spin2 x))
(lemma bad ((o : (option (-> int int)))) (ensures true)
  (let ((k (List.map (Option.value o (lambda ((y : int)) y)) [0]))) ()))
(fn boom ((n : int)) : int (let ((o (Some spin2))) (do (bad o) 0)))
