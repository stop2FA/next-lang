(test-io "hello"
  (lambda ((env : Eio.env)) (do (Eio.Flow.copy_string "hello\n" (Eio.Stdenv.stdout env)) true)))
