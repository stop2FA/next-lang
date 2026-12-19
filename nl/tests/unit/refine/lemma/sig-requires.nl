(module M
  (sig (lemma pos ((n : int)) (requires (> n 0)) (ensures (> n 0))))
  (lemma pos ((n : int)) (requires (> n 0)) (ensures (> n 0)) ()))
(fn f ((n : int)) : int (do (M.pos n) n))
