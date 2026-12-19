(module M
  (fn loop ((n : int)) : int (partial "server loop") (loop n))
  (fn serve ((n : int)) : int (loop n)))

(fn spin ((n : int)) : int (partial "event loop") (spin n))

(fn wait ((env : Eio.env)) : unit
  (Eio.Switch.run
    (lambda ((sw : Eio.sw))
      (let ((sock (Eio.Net.listen sw (Eio.Stdenv.net env) "127.0.0.1" 8099)))
        (match (Eio.Net.accept sw sock)
          ((tuple flow _) (Eio.Flow.close flow)))))))

(fn main ((env : Eio.env)) : unit
  (if (= (M.serve 1) 0) (wait env) (wait env)))
