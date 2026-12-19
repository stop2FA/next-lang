(module M
  (val k : int 1))

(fn g2 ((x : {x : int | (> x k)})) : int
  (ensures (> result 0))
  x)

(open M)

(fn g1 ((x : {x : int | (> x k)})) : int
  (ensures (> result 0))
  x)

