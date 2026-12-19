(type shape (| (Circle float) (Rect float float) (Tri float float float) Empty))
(fn area ((s : shape)) : float
  (match s ((Circle r) r) ((Rect w h) w)))
