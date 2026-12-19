(type (expr a)
  (gadt (Lit ((n : int)) (expr int))
    (Box ((t : tree)) (expr tree)))
  (and tree (| Leaf (Node (expr int)))))

(fn ev ((e : (expr a))) : int (match e ((Lit n) n) ((Box t) (sum t))))

(fn sum ((t : tree)) : int (match t (Leaf 0) ((Node e) (ev e))))
