(type (tree a) (| Leaf (Node (tree a) a (tree a))) (derive show))

(val t : string (show-tree Format.pp-int (Node Leaf 1 Leaf)))
