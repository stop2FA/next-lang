(fn down ((n : int)) : int
  (decreases n)
  (if (= n 0) 0 (down (- n 1))))

(fn down-nat ((n : {n : int | (>= n 0)})) : int
  (decreases n)
  (if (= n 0) 0 (down-nat (- n 1))))
