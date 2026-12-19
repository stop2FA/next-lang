(import Bad (ocaml "bad.nli"))

(fn main ((env : Eio.env)) : unit (Eio.Flow.copy_string "x\n" (Eio.Stdenv.stdout env)))
