(import Sys (ocaml "sys.nli"))

(fn home () : (option string)
  (Sys.getenv? "HOME"))
