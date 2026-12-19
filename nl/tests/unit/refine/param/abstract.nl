(module Bag
  (sig
    (measure all_le ((l : (list int)) (k : int)) : bool)
    (val check : (-> (l : (list int)) (k : int) bool)))
  (measure all_le ((l : (list int)) (k : int)) : bool
    (match l ([] true) ((:: h t) (and (<= h k) (all_le t k)))))
  (fn check ((l : (list int)) (k : int)) : bool
    (match l
      ([] true)
      ((:: h t) (do (assert (=> (and (<= h k) (all_le t k)) (all_le l k))) true)))))

(fn client ((h : int) (t : (list int)) (k : int)) : (list int)
  (requires (and (<= h k) (Bag.all_le t k)))
  (ensures (Bag.all_le result k))
  (:: h t))
