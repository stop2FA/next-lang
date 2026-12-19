(type point (record (x : int) (y : int)) (derive eq compare hash))

(type shape (| (Circle float) (Rect float float) Empty) (derive eq compare hash))

(type (tree a) (| Leaf (Node (tree a) a (tree a))) (derive eq compare hash))

(type handler (record (id : int) (f : (-> int int) (opaque))) (derive eq compare hash))

(type misc (record (s : string) (o : (option int)) (l : (list int)) (t : (tuple int bool)) (u : unit)) (derive eq compare hash))

(type rar (record (r : (result int string)) (a : (array int))) (derive eq compare hash))

(fn mkr ((r : (result int string)) (l : (list int))) : rar {r r a (Array.of_list l)})

(fn sign ((n : int)) : string
  (Int.to_string (Int.compare n 0)))

(fn b ((x : bool)) : string (Bool.to-string x))

(fn main ((env : Eio.env)) : unit
  (Eio.Flow.copy_string
    (^ (String.concat "\n"
         [(b (equal-point {x 1 y 2} {x 1 y 2}))
          (b (equal-point {x 1 y 2} {x 1 y 3}))
          (sign (compare-point {x 1 y 2} {x 1 y 3}))
          (sign (compare-point {x 2 y 0} {x 1 y 3}))
          (sign (compare-point {x 1 y 2} {x 1 y 2}))
          (sign (compare-shape (Circle 1.0) (Rect 1.0 2.0)))
          (sign (compare-shape (Rect 1.0 2.0) Empty))
          (sign (compare-shape Empty (Circle 1.0)))
          (sign (compare-shape (Rect 1.0 2.0) (Rect 1.0 1.0)))
          (b (equal-shape Empty Empty))
          (b (equal-shape (Circle 1.0) (Rect 1.0 2.0)))
          (b (equal-tree Int.equal (Node Leaf 1 Leaf) (Node Leaf 1 Leaf)))
          (b (equal-tree Int.equal (Node Leaf 1 Leaf) (Node Leaf 2 Leaf)))
          (sign (compare-tree Int.compare (Node Leaf 1 Leaf) (Node Leaf 2 Leaf)))
          (sign (compare-tree Int.compare Leaf (Node Leaf 2 Leaf)))
          (b (= (hash-point {x 1 y 2}) (hash-point {x 1 y 2})))
          (b (= (hash-point {x 1 y 2}) (hash-point {x 2 y 1})))
          (b (= (hash-tree Hash.fold-int (Node Leaf 1 Leaf)) (hash-tree Hash.fold-int (Node Leaf 1 Leaf))))
          (b (equal-handler {id 1 f (lambda ((n : int)) n)} {id 1 f (lambda ((n : int)) (+ n 1))}))
          (sign (compare-handler {id 1 f (lambda ((n : int)) n)} {id 2 f (lambda ((n : int)) n)}))
          (b (= (hash-handler {id 1 f (lambda ((n : int)) n)}) (hash-handler {id 1 f (lambda ((n : int)) (+ n 1))})))
          (b (equal-misc {s "a" o (Some 1) l [1 2] t (tuple 1 true) u ()} {s "a" o (Some 1) l [1 2] t (tuple 1 true) u ()}))
          (b (equal-misc {s "a" o (Some 1) l [1 2] t (tuple 1 true) u ()} {s "a" o None l [1 2] t (tuple 1 true) u ()}))
          (sign (compare-misc {s "a" o (Some 1) l [1 2] t (tuple 1 true) u ()} {s "a" o (Some 1) l [1 3] t (tuple 1 true) u ()}))
          (b (= (hash-misc {s "a" o (Some 1) l [1 2] t (tuple 1 true) u ()}) (hash-misc {s "a" o (Some 1) l [1 2] t (tuple 1 true) u ()})))
          (b (equal-rar (mkr (Ok 1) [1 2]) (mkr (Ok 1) [1 2])))
          (b (equal-rar (mkr (Ok 1) [1 2]) (mkr (Error "e") [1 2])))
          (sign (compare-rar (mkr (Ok 1) [1 2]) (mkr (Error "e") [1 2])))
          (sign (compare-rar (mkr (Ok 1) [1 2]) (mkr (Ok 1) [1 3])))
          (sign (compare-rar (mkr (Ok 1) [1 2]) (mkr (Ok 1) [1 2])))
          (b (= (hash-rar (mkr (Ok 1) [1 2])) (hash-rar (mkr (Ok 1) [1 2]))))
          (b (= (hash-rar (mkr (Ok 1) [1 2])) (hash-rar (mkr (Error "e") [1 2]))))])
       "\n")
    (Eio.Stdenv.stdout env)))
