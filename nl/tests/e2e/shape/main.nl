(type shape (| (Circle float) (Rect float float) Empty))

(fn area ((s : shape)) : float
  (match s
    ((Circle r) (*. 3.14159 (*. r r)))
    ((Rect w h) (*. w h))
    (Empty 0.0)))

(fn main ((env : Eio.env)) : unit
  (Eio.Flow.copy_string
    (^ (String.concat "\n" (List.map (lambda ((s : shape)) (Float.to_string (area s))) [(Circle 1.0) (Rect 2.0 3.5) Empty]))
       "\n")
    (Eio.Stdenv.stdout env)))
