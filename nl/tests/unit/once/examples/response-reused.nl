(fn late ((name : string)) : string
  (let ((r (Response.body (Response.start 200) "hello"))
        (s (Response.finish r))
        (r2 (Response.more r name)))
    (^ (Response.wire s) (Response.wire (Response.finish r2)))))
