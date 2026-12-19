(fn rd ((p : Eio.path)) : (result string Eio.Path.read-error)
  (Eio.Path.load-max p ~max:Int.max_int))
