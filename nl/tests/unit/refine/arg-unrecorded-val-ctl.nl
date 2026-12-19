(module M
  (val k : int 1))

(fn g2 ((x : {x : int | (> x k)})) : int
  (ensures (> result 0))
  x)

(val k : int -5)

(open M)

(fn g1 ((x : {x : int | (> x k)})) : int
  (ensures (> result 0))
  x)

