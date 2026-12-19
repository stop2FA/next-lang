(fn main ((env : Eio.env)) : unit
  (Eio.Flow.copy_string
    (Int.to_string
      (List.fold_left (lambda ((a : int) (b : int)) (+ a b)) 0
        (Par.with_pool env 2
          (lambda ((pool : Par.pool))
            (Par.map pool (lambda ((x : int)) (if (= x 2) (todo "later") x)) [1 2 3])))))
    (Eio.Stdenv.stdout env)))
