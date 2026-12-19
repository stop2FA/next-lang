(type point
  (record (x : int) (y : int (default 0)) (z : string (key "zed") (default ""))
          (f : (-> int int) (opaque) (default (lambda ((n : int)) n))))
  (derive yojson))

(type shape (| (Circle float) (Rect float float) Empty) (derive yojson))

(type (tree a) (| Leaf (Node (tree a) a (tree a))) (derive yojson))

(type misc (record (o : (option int)) (t : (tuple int bool)) (l : (list int))) (derive yojson))

(val j : Yojson.Safe.t (shape-to-yojson (Circle 3.0)))
