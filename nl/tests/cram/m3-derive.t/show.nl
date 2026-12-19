(type point (record (x : int) (y : int)) (derive show))

(type shape (| (Circle float) (Rect float float) Empty) (derive show))

(val origin : string (show-point {x 0 y 0}))
