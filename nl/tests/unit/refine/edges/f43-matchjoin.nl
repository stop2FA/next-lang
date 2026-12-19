(type t (| A B C))
(fn f ((x : t)) : int (let ((y (match x (A 1) (B 2) (C 0)))) (/ 10 y)))
