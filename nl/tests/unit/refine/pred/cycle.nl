(pred p ((x : int)) (q x))
(pred q ((x : int)) (p x))
(fn f ((n : int)) : int
  (requires (p n))
  n)
