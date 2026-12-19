(import Io (ocaml "io.nli"))

(fn rm ((p : string)) : (result unit (| (Unix_error string string string))) (Io.unlink p))
(fn port ((s : string)) : (result int (| (Failure string))) (Io.to-int s))
