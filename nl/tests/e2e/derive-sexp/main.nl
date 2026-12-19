(type point (record (x : int) (y : int)) (derive sexp eq))

(type shape (| (Circle float) (Rect float float) Empty Red) (derive sexp eq))

(type n int (derive sexp))

(type (tree a) (| Leaf (Node (tree a) a (tree a))) (derive sexp eq))

(type misc
  (record (o : (option int)) (t : (tuple int bool)) (l : (list string)) (a : (array float))
          (r : (result int string)) (u : unit) (c : char) (b : bool))
  (derive sexp eq))

(fn show-sexp ((s : Sexp.t)) : string (Sexp.to-string s))

(fn b ((x : bool)) : string (Bool.to-string x))

(fn rt-point ((p : point)) : string
  (match (point-of-sexp (point-to-sexp p))
    ((Ok q) (b (equal-point p q)))
    ((Error (Sexp_error m)) m)))

(fn rt-shape ((s : shape)) : string
  (match (shape-of-sexp (shape-to-sexp s))
    ((Ok q) (b (equal-shape s q)))
    ((Error (Sexp_error m)) m)))

(fn rt-tree ((t : (tree int))) : string
  (match (tree-of-sexp n-of-sexp (tree-to-sexp n-to-sexp t))
    ((Ok q) (b (equal-tree Int.equal t q)))
    ((Error (Sexp_error m)) m)))

(fn rt-misc ((m : misc)) : string
  (match (misc-of-sexp (misc-to-sexp m))
    ((Ok q) (b (equal-misc m q)))
    ((Error (Sexp_error e)) e)))

(fn err-shape ((s : Sexp.t)) : string
  (match (shape-of-sexp s)
    ((Ok _) "Ok")
    ((Error (Sexp_error m)) (^ "Error: " m))))

(fn main ((env : Eio.env)) : unit
  (let ((misc {o (Some 4) t (tuple 1 true) l ["a" "b"] a (Array.of_list [1.5]) r (Error "bad") u () c 'z' b false}))
    (Eio.Flow.copy_string
      (^ (String.concat "\n"
           [(show-sexp (point-to-sexp {x 1 y 2}))
            (show-sexp (shape-to-sexp (Circle 3.0)))
            (show-sexp (shape-to-sexp Red))
            (show-sexp (tree-to-sexp n-to-sexp (Node Leaf 1 Leaf)))
            (show-sexp (misc-to-sexp misc))
            (rt-point {x -1 y 7})
            (rt-shape (Circle 3.0))
            (rt-shape Empty)
            (rt-tree (Node (Node Leaf 1 Leaf) 2 Leaf))
            (rt-misc misc)
            (err-shape (Sexp.Atom "Square"))
            (err-shape (Sexp.List [(Sexp.Atom "Circle")]))
            (err-shape (Sexp.List []))
            (err-shape (Sexp.List [(Sexp.Atom "Circle") (Sexp.Atom "x")]))])
         "\n")
      (Eio.Stdenv.stdout env))))
