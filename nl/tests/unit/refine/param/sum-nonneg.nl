(measure weight ((l : (list (list int))) (k : int)) : int
  (match l ([] 0) ((:: h t) (+ (* (len h) (len h)) (weight t k)))))

(measure slack ((l : (list int)) (k : int)) : int
  (match l ([] 0) ((:: h t) (+ k (slack t k)))))

(fn f ((l : (list (list int))) (k : int)) : bool
  (ensures (>= (weight l k) 0))
  true)

(fn g ((l : (list int))) : bool
  (ensures (>= (slack l 3) 0))
  true)
