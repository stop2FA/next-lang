(fn ratio ((a : int) (b : int)) : int (/ a b))

(fn main ((env : Eio.env)) : unit
  (do
    (Eio.Flow.copy_string (^ (Int.to_string (ratio 7 2)) "\n") (Eio.Stdenv.stdout env))
    (Eio.Flow.copy_string (^ (Int.to_string (ratio 1 0)) "\n") (Eio.Stdenv.stdout env))))
