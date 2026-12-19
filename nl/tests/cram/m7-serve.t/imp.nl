(import Sys (ocaml "sig.nli"))

(fn home () : (option string)
  (Sys.getenv? "HOME"))
