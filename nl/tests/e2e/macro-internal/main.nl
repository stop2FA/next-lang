(module M (sig (macro twice) (val n : int))
  (fn helper ((x : int)) : int (* 2 x))
  (val n : int 1)
  (defmacro twice :usage "(twice x)"
    ((_ x) (helper (helper x)))))
(fn main ((env : Eio.env)) : unit
  (let ((helper 0))
    (Eio.Flow.copy_string (^ (Int.to_string (+ helper (M.twice 3))) "\n") (Eio.Stdenv.stdout env))))
