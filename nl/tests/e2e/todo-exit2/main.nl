(fn later ((n : int)) : string (todo "later"))

(fn main ((env : Eio.env)) : unit
  (do
    (Eio.Flow.copy_string "before\n" (Eio.Stdenv.stdout env))
    (Eio.Flow.copy_string (later 1) (Eio.Stdenv.stdout env))))
