(type shape
  (| (Circle float) (Rect float float) Empty))

(fn area ((s : shape)) : float
  (match s
    ((Circle r) (*. 3.14159 (*. r r)))
    ((Rect w h) (*. w h))
    (Empty 0.0)))
