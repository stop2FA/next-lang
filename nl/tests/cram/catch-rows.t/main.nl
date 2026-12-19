(import Io (ocaml "io.nli"))

(fn port ((s : string)) : (result int (| Not_found (Failure string)))
  (let? ((v (Io.getenv s)) (n (Io.to-int v))) (Ok n)))

(fn rm ((p : string)) : (result unit (| (Unix_error string string string))) (Io.unlink p))
