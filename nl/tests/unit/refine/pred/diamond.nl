(pred base ((x : int)) (> x 0))
(pred left ((x : int)) (base x))
(pred right ((x : int)) (and (base x) (< x 100)))
(pred top ((x : int)) (and (left x) (right x)))
(fn f ((n : int)) : int
  (requires (top n))
  (ensures (base result))
  n)
