(type point (record (x : int) (y : int)) (derive gen))

(type shape (| (Circle float) (Rect float float) Empty) (derive gen))

(type (tree a) (| Leaf (Node (tree a) a (tree a))) (derive gen))

(val trees : (Gen.t (tree int)) (gen-tree Gen.small-int))

(fn main ((env : Eio.env)) : unit
  (Eio.Flow.copy_string "ok\n" (Eio.Stdenv.stdout env)))
