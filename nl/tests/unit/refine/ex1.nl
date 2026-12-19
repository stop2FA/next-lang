(type nat {v : int | (<= 0 v)})

(fn sum-from ((v : (array int)) (i : {i : int | (and (<= 0 i) (<= i (alen v)))})) : int
  (decreases (- (alen v) i))
  (if (= i (Array.length v))
      0
      (+ (Array.get! v i) (sum-from v (+ i 1)))))
