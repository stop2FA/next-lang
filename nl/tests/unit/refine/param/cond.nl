(measure all_le ((l : (list int)) (k : int)) : bool
  (match l ([] true) ((:: h t) (and (<= h k) (all_le t k)))))

(fn guarded ((a : (list int)) (b : (list int)) (c : bool)) : int
  (requires (=> c (= a b)))
  (match b ([] (do (assert (all_le a 0)) 0)) ((:: h t) 1)))

(fn orr ((a : (list int)) (b : (list int)) (c : bool)) : int
  (requires (or c (= a b)))
  (match b ([] (do (assert (all_le a 0)) 0)) ((:: h t) 1)))

(fn uncond ((a : (list int)) (b : (list int))) : int
  (requires (= a b))
  (match b ([] (do (assert (all_le a 0)) 0)) ((:: h t) 1)))

(fn escaped ((b : (list int))) : int
  (let ((n (match b ([] 0) ((:: h t) 1))))
    (do (assert (all_le b 0)) n)))
