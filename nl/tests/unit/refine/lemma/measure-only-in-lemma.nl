(measure count_m ((ls : (list int))) : int
  (match ls
    ([] 0)
    ((:: h t) (+ 1 (count_m t)))))

(lemma count_nonneg ((ls : (list int)))
  (ensures (>= (count_m ls) 0))
  (match ls
    ([] ())
    ((:: h t) (let ((n (count_m t))) (count_nonneg t)))))

(fn size ((ls : (list int))) : int
  (do (count_nonneg ls) (List.length ls)))
