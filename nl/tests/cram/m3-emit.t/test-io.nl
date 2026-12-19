(test-io "stdout is reachable"
  (lambda ((env : Eio.env))
    (do (Eio.Flow.copy_string "" (Eio.Stdenv.stdout env))
        true)))
