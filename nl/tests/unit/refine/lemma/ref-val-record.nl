(fn spin2 ((x : int)) : int (partial "diverges") (spin2 x))
(type box (record (fs : (list (-> int int))) (k : int)))
(val gb : box {fs [spin2] k 1})
(lemma bad ((n : int)) (ensures true) (let ((k (List.fold_right Option.map (. gb fs) (Some 0)))) ()))
