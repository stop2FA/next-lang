(fn main ((env : Eio.env)) : unit
  (match (Eio.Path.load-max (Eio.Path.join (Eio.Stdenv.fs env) "/") ~max:8)
    ((Ok _) ())
    ((Error _) ())))
