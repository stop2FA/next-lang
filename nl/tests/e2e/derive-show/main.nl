(type point (record (x : int) (y : int)) (derive show))

(type shape (| (Circle float) (Rect float float) Empty) (derive show))

(type (tree a) (| Leaf (Node (tree a) a (tree a))) (derive show))

(type ids (list int) (derive show))

(type (box f) (record (fmt : f) (v : int)) (derive show))

(type misc (record (s : string) (c : char) (r : float) (u : unit) (o : (option int))) (derive show))

(type wrap (| (W (option int)) (P (tuple int bool))) (derive show))

(fn main ((env : Eio.env)) : unit
  (Eio.Flow.copy_string
    (^ (String.concat "\n"
         [(show-point {x 1 y -2})
          (show-shape (Circle 3.0))
          (show-shape (Rect 1.0 2.0))
          (show-shape Empty)
          (show-tree Format.pp-int (Node Leaf 1 Leaf))
          (show-ids [1 2])
          (show-box Format.pp-int {fmt 1 v 2})
          (show-misc {s "a\"b" c 'c' r 0.5 u () o None})
          (show-wrap (W (Some -1)))
          (show-wrap (P (tuple 1 true)))])
       "\n")
    (Eio.Stdenv.stdout env)))
