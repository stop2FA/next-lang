(type point (record (x : int) (y : int (default 0))) (derive sexp))

(type shape (| (Circle float) (Rect float float) Empty) (derive sexp))

(type (tree a) (| Leaf (Node (tree a) a (tree a))) (derive sexp))

(type misc (record (o : (option int)) (t : (tuple int bool)) (l : (list int))) (derive sexp))

(val s : Sexp.t (shape-to-sexp (Circle 3.0)))
