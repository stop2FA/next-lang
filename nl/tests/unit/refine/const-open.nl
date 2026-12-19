(val k : int 1)
(module M
  (val k : int -5))
(open M)
(fn f ((x : {x : int | (> x k)})) : int x)
(fn g ((u : int)) : int (f 0))
(fn main ((env : Eio.env)) : unit (do (Eio.Flow.copy_string "x" (Eio.Stdenv.stdout env))))
