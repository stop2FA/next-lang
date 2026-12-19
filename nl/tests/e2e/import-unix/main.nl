(require unix)
(import Unix (ocaml "unix.nli"))

(fn main ((env : Eio.env)) : unit
  (Eio.Flow.copy_string
    (if (> (Unix.gettimeofday ()) 0.0) "positive\n" "not positive\n")
    (Eio.Stdenv.stdout env)))
