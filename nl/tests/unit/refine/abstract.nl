(type nat {v : int | (<= 0 v)})

(module Box
  (sig
    (type t)
    (measure size ((b : t)) : int)
    (val make : (-> (n : nat) t))
    (val inside : (-> (b : t) int)))
  (type t (record (n : nat)))
  (measure size ((b : t)) : int (match b ({n} n)))
  (fn make ((n : nat)) : t {n n})
  (fn inside ((b : t)) : int
    (do (assert (>= (size b) 0))
        (size b))))

(fn outside ((b : Box.t)) : int
  (do (assert (>= (Box.size b) 0))
      (Box.size b)))
