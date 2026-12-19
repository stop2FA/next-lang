(val files : Https.origin (Https.origin "https://files.example.test"))

(fn known-path? ((r : Web.request)) : bool
  (match (Web.path-of r)
    ([z x y] (and (Req.equal? z "0") (and (Req.equal? x "0") (Req.equal? y "0.png"))))
    (_ false)))

(fn serve-file ((r : Web.request)) : Web.response
  (match (Web.method-of r)
    (Web.Get (if (known-path? r) (Web.respond 200 "image/png" "PNG") Web.not-found))
    (_ (Web.empty 405))))

(fn fetch ((path : (list string))) : Https.request
  (Https.with-max-body 1048576
    (Https.with-timeout (Duration.of-ms 5000) (Https.get files path))))

(fn status-and-length ((o : (Outcome.t Https.response Https.error))) : (option (tuple int int))
  (match o
    ((Outcome.Done r) (Some (tuple (Https.status-of r) (Req.length (Https.body-of r)))))
    (_ None)))

(test-io "a file GET is Done 200 with a 3-byte body"
  (lambda ((env : Eio.env))
    (= (status-and-length (Https.send (Https.Test.client serve-file) (fetch ["0" "0" "0.png"])))
       (Some (tuple 200 3)))))

(test-io "a missing file is Done 404, not an error"
  (lambda ((env : Eio.env))
    (match (status-and-length (Https.send (Https.Test.client serve-file) (fetch ["0" "0" "1.png"])))
      ((Some (tuple s _)) (= s 404))
      (None false))))

(test "the file request line"
  (= (Https.Test.request-line (fetch ["0" "0" "0.png"])) "GET /0/0/0.png HTTP/1.1"))

(test "a plain-http upstream from config is refused"
  (Option.is_none (Https.origin-of-config? "http://files.example.test")))

(test "an https upstream from config is accepted"
  (match (Https.origin-of-config? "https://files.example.test")
    ((Some o) (= (Https.host-of o) "files.example.test"))
    (None false)))

(test-io "a file GET through get-url? and the installed test client is Done 200"
  (lambda ((env : Eio.env))
    (let ((u (Https.Test.install serve-file)))
      (match (Https.get-url? "https://files.example.test/0/0/0.png")
        ((Some r)
         (match (Https.client-of-net (Eio.Stdenv.net env))
           ((Ok c) (= (status-and-length (Https.send c (Https.with-timeout (Duration.of-seconds 5) r))) (Some (tuple 200 3))))
           ((Error _) false)))
        (None false)))))
