(import L (ocaml "lst.nli"))
(fn f ((n : int)) : (option int) (L.assoc? 0 (List.init n (lambda ((i : int)) (tuple i i)))))
