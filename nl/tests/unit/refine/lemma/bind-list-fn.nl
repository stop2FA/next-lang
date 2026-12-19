(fn spin2 ((x : int)) : int (partial "diverges") (spin2 x))
(lemma bad ((fs : (list (-> int int)))) (ensures true)
  (let ((k (List.fold_right Option.map fs (Some 0)))) ()))
(fn boom ((n : int)) : int (let ((fs [spin2])) (do (bad fs) 0)))
