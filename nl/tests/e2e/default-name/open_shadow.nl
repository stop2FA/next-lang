(module S (type t (| Red Blue)) (fn get ((x : int)) : int (+ x 100)))
(type t (| Red Green))
(fn get ((x : int)) : int x)
(open S)
(fn use ((x : int)) : int (get x))
(fn shade ((c : t)) : string (match c (Red "red") (Blue "blue")))
(fn main ((env : Eio.env)) : unit
  (Eio.Flow.copy_string (^ (Int.to_string (use 1)) (^ " " (^ (shade Blue) "\n"))) (Eio.Stdenv.stdout env)))
