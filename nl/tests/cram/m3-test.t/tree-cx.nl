(type point (record (x : int) (y : int)) (derive gen show))

(type (tree a) (| Leaf (Node (tree a) a (tree a))) (derive show gen))

(property "only leaves" ((t (gen-tree gen-point))) (match t (Leaf true) ((Node _ _ _) false)))
