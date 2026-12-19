(fn main ((env : Eio.env)) : unit
  (let ((r (ref (Error A))))
    (do
      (Eio.Flow.copy_string (match (deref r) ((Ok v) (Int.to_string v)) ((Error A) "A") ((Error e) "other")) (Eio.Stdenv.stdout env))
      (set! r (Error C)))))
