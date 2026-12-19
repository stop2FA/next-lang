(import P (ocaml "nli-pure.nli"))
(lemma a2 ((n : int)) (ensures true) (let ((k (P.pure1 n))) ()))
(fn g ((n : int)) : int (do (a2 n) 0))
