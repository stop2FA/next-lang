(sig M (val keep : (-> Proc.mgr Proc.mgr)))
(import Proc (ocaml "proc.nli"))
(fn keep ((m : Proc.mgr)) : Proc.mgr m)
