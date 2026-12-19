(sig M
  (val g : (-> C.cb int))
  (val h : (-> (list C.pr) int))
  (val k : (-> int C.cb C.cb)))
(import C (ocaml "compound.nli"))
(fn g ((c : C.cb)) : int (let ((_ c)) 0))
(fn h ((c : (list C.pr))) : int (List.length c))
(fn k ((n : int) (c : C.cb)) : C.cb (let ((_ n)) c))
