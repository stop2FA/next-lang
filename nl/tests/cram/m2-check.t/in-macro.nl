(type color (| Red Green Blue))

(fn pick ((c : color) (b : bool)) : string
  (cond (b "b") (else (match c (Red "red")))))
