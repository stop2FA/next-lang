(fn pick ((a : (array int))) : int (Array.get! a 7))

(fn main ((env : Eio.env)) : unit
  (Eio.Flow.copy_string (^ (Int.to_string (pick (Array.make 3 0))) "\n") (Eio.Stdenv.stdout env)))
