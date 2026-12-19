(fn rd ((p : Eio.path)) : (result string Eio.Path.read-error)
  (let ((max_int 1024))
    (Eio.Path.load-max p ~max:max_int)))
