(import Facts (ocaml "nli-lemma.nli"))

(fn dbl ((n : {n : int | (and (<= 0 n) (<= n 1000))})) : {r : int | (>= r n)}
  (do (Facts.dbl_ge n) (+ n n)))
