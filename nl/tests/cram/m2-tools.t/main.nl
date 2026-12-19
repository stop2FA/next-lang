(fn main ((env : Eio.env)) : unit
  (Eio.Flow.copy_string "hi\n" (Eio.Stdenv.stdout env)))
