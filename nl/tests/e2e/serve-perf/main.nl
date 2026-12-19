(fn main ((env : Eio.env)) : unit
  (Eio.Flow.copy_string "serve-perf\n" (Eio.Stdenv.stdout env)))
