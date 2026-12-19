(val cap : int 10)

(pred small ((v : int)) (< v cap))

(fn f ((n : int) (k : {k : int | (and (<> k 0) (> (/ n k) 2) (small k) (in_range n))})) : int (/ n k))

(fn main ((env : Eio.env)) : unit
  (do
    (Eio.Flow.copy_string (^ (Int.to_string (f 100 5)) "\n") (Eio.Stdenv.stdout env))
    (Eio.Flow.copy_string (^ (Int.to_string (f 1 0)) "\n") (Eio.Stdenv.stdout env))))
