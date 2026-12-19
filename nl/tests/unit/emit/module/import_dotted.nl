(import Stdlib.Int32 (ocaml "int32.nli"))
(import Stdlib.Int64 (ocaml "int64.nli"))
(sig M (val s : (-> int string)))
(fn s ((n : int)) : string (Stdlib.Int64.to_string (Stdlib.Int64.of_int32 (Stdlib.Int32.of_int n))))
