(type point (record (x : int) (y : int)) (derive yojson eq))

(type shape (| (Circle float) (Rect float float) Empty Red) (derive yojson eq))

(type n int (derive yojson))

(type (tree a) (| Leaf (Node (tree a) a (tree a))) (derive yojson eq))

(type config
  (record (name : string (key "n")) (retries : int (default 3)) (cb : (-> int int) (opaque) (default (lambda ((n : int)) n))))
  (derive yojson))

(type misc
  (record (o : (option int)) (t : (tuple int bool)) (l : (list string)) (a : (array float))
          (r : (result int string)) (u : unit) (c : char) (b : bool))
  (derive yojson eq))

(fn show-json ((j : Yojson.Safe.t)) : string (Yojson.Safe.to-string j))

(fn b ((x : bool)) : string (Bool.to-string x))

(fn rt-point ((p : point)) : string
  (match (point-of-yojson (point-to-yojson p))
    ((Ok q) (b (equal-point p q)))
    ((Error (Json_error m)) m)))

(fn rt-shape ((s : shape)) : string
  (match (shape-of-yojson (shape-to-yojson s))
    ((Ok q) (b (equal-shape s q)))
    ((Error (Json_error m)) m)))

(fn rt-tree ((t : (tree int))) : string
  (match (tree-of-yojson n-of-yojson (tree-to-yojson n-to-yojson t))
    ((Ok q) (b (equal-tree Int.equal t q)))
    ((Error (Json_error m)) m)))

(fn rt-misc ((m : misc)) : string
  (match (misc-of-yojson (misc-to-yojson m))
    ((Ok q) (b (equal-misc m q)))
    ((Error (Json_error e)) e)))

(fn main ((env : Eio.env)) : unit
  (let ((misc {o (Some 4) t (tuple 1 true) l ["a" "b"] a (Array.of_list [1.5]) r (Error "bad") u () c 'z' b false}))
    (Eio.Flow.copy_string
      (^ (String.concat "\n"
           [(show-json (point-to-yojson {x 1 y 2}))
            (show-json (shape-to-yojson (Circle 3.0)))
            (show-json (shape-to-yojson (Rect 1.0 2.5)))
            (show-json (shape-to-yojson Red))
            (show-json (tree-to-yojson n-to-yojson (Node (Node Leaf 1 Leaf) 2 Leaf)))
            (show-json (config-to-yojson {name "srv" retries 5 cb (lambda ((n : int)) n)}))
            (show-json (misc-to-yojson misc))
            (rt-point {x -1 y 7})
            (rt-shape (Circle 3.0))
            (rt-shape Empty)
            (rt-tree (Node (Node Leaf 1 Leaf) 2 Leaf))
            (rt-misc misc)
            (match (config-of-yojson (match (Yojson.Safe.from-string "{\"n\":\"a\"}") ((Ok j) j) ((Error _) (Yojson.Safe.make Yojson.Safe.Null))))
              ((Ok c) (^ (. c name) (^ " " (Int.to_string (. c retries)))))
              ((Error (Json_error m)) m))])
         "\n")
      (Eio.Stdenv.stdout env))))
