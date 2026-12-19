(type c (| A B (C int)))
(fn f ((x : c)) : int (match x ((or A B) 0) ((C n) (/ 1 n))))
