(sig M
  (val stamp : (-> Eio.env (option float)))
  (val read : (-> Eio.path (option string))))

(fn stamp ((env : Eio.env)) : (option float) (Eio.Path.mtime? (Eio.Stdenv.fs env)))

(fn read ((p : Eio.path)) : (option string) (Eio.Path.load? p))
