(fn h ((x : int) (o : (option int))) : {v : int | (> v 0)}
  (requires (> x 0))
  (match o ((Some x) x) (None 1)))
