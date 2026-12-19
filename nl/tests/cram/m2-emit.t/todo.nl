(type op (| Add Sub Mul))

(fn eval ((o : op) (a : int) (b : int)) : int
  (match o (Add (+ a b)) (Sub (- a b)) (Mul (todo "Mul"))))
