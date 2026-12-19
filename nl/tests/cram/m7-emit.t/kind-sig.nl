(sig KindSig
  (val kindOf : (-> Eio.path (option Eio.Path.kind))))

(fn kindOf ((p : Eio.path)) : (option Eio.Path.kind)
  (Eio.Path.kind? p))
