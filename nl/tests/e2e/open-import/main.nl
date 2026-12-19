(import Filename (ocaml "filename.nli"))
(open Filename)

(fn main ((env : Eio.env)) : unit
  (Eio.Flow.copy_string (String.concat "\n" [ (basename "/a/b.txt") (Filename.dirname "/a/b.txt") "" ]) (Eio.Stdenv.stdout env)))
