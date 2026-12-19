(measure isn ((o : (option int))) : bool (match o (None true) ((Some _) false)))
(fn f ((o : (option int))) : {r : int | (= r 1)} (match o (None 1) ((Some _) (if (isn o) 1 2))))
