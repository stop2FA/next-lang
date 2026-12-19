(type point (record (x : int) (y : int)) (derive gen))

(type (tree a) (| Leaf (Node (tree a) a (tree a))) (derive gen))

(type shape (| (Circle float) (Rect float float) (Poly (list (tuple int int))) Empty) (derive gen))

(val trees : (Gen.t (tree int)) (gen-tree Gen.small-int))
