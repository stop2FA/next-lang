(type point (record (x : int) (y : int)) (derive eq compare hash))

(type (tree a) (| Leaf (Node (tree a) a (tree a))) (derive eq compare hash))

(type w (| (W (list int))) (derive eq))

(val same : bool (equal-point {x 1 y 2} {x 1 y 2}))
