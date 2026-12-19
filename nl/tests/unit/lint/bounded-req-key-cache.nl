(fn note ((c : (Bounded.Cache.t (tuple Req.text Req.text) int)) (now : Bounded.stamp) (host : Req.text) (path : Req.text)) : Bounded.added
  (Bounded.Cache.add c ~now (tuple host path) 1))
