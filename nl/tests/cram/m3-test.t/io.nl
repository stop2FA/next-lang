(test-io "writes"
  (lambda ((env : Eio.env))
    (do (Eio.Flow.copy_string "hello from test\n" (Eio.Stdenv.stdout env))
        true)))
