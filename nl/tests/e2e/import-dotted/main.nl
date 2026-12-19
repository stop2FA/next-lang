(import Stdlib.Int32 (ocaml "int32.nli"))
(import Stdlib.Int64 (ocaml "int64.nli"))

(fn main ((env : Eio.env)) : unit
  (Eio.Flow.copy_string (Stdlib.Int64.to_string (Stdlib.Int64.of_int32 (Stdlib.Int32.of_int (+ 41 1)))) (Eio.Stdenv.stdout env)))
