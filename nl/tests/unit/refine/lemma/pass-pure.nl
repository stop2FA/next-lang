(lemma abs_map ((l : (list int)))
  (ensures (>= (len l) 0))
  (let ((m (List.map Int.abs l))) ()))
(fn g ((l : (list int))) : int (do (abs_map l) (List.length l)))
