(type tree (| Leaf (Node tree int tree)))

(fn insert ((x : int) (t : tree)) : tree
  (match t
    (Leaf (Node Leaf x Leaf))
    ((Node l v r)
      (if (< x v)
          (Node (insert x l) v r)
          (if (> x v)
              (Node l v (insert x r))
              t)))))

(fn member ((x : int) (t : tree)) : bool
  (match t
    (Leaf false)
    ((Node l v r)
      (if (= x v)
          true
          (if (< x v)
              (member x l)
              (member x r))))))
