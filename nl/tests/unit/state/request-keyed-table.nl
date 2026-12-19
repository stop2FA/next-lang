(fn note ((t : (Hashtbl.t (tuple Req.text Req.text) int)) (host : Req.text) (path : Req.text)) : unit
  (Hashtbl.replace t (tuple host path) 1))
