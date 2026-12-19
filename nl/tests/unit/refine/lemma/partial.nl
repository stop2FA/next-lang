(lemma spin ((n : int))
  (partial "never returns")
  (ensures (= n n))
  (spin n))
