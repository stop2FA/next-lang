(fn double-all ((xs : (list int))) : (list int)
  (List.map (lambda ((x : int)) (* 2 x)) xs))

(fn first ((xs : (list int))) : (option int) (List.hd? xs))
