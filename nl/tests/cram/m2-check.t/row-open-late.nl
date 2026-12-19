(fn main ((env : Eio.env)) : unit
  (let ((r (ref (Error A))))
    (do
      (List.iter
        (lambda ((i : int))
          (do
            (Eio.Flow.copy_string (match (deref r) ((Ok v) (Int.to_string v)) ((Error A) "A\n")) (Eio.Stdenv.stdout env))
            (set! r (Error C))))
        [1 2]))))
