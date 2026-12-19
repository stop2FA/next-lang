(type (expr a) (gadt (Int ((n : int)) (expr int)) (Bool ((b : bool)) (expr bool))))
(module M (sig (type t)) (type t int))
(fn f ((e : (expr M.t))) : int (match e ((Int n) n) (_ 0)))
