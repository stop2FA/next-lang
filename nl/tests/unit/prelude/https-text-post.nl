(val upstream : Https.origin (Https.origin "https://text.example.test"))

(fn echo-length ((r : Web.request)) : Web.response
  (match (Web.method-of r)
    (Web.Post (Web.respond 200 "text/plain" (Int.to_string (Req.length (Web.body-of r)))))
    (_ (Web.empty 405))))

(fn text-request ((lines : (list string))) : Https.request
  (Https.with-header "X-Trace" "t1"
    (Https.post upstream ["v2" "lines"] ~content_type:"text/plain" (String.concat "\n" lines))))

(fn body-text ((o : (Outcome.t Https.response Https.error))) : string
  (match o
    ((Outcome.Done r) (Req.unchecked (Https.body-of r)))
    ((Outcome.Refused _) "refused")
    ((Outcome.Unknown _) "unknown")))

(test-io "the server sees the joined body"
  (lambda ((env : Eio.env))
    (= (body-text (Https.send (Https.Test.client echo-length) (text-request ["alpha" "beta" "gamma"])))
       "16")))

(test-io "a send inside Clock.with-timeout? finishes in time"
  (lambda ((env : Eio.env))
    (match
      (Eio.Clock.with-timeout? (Eio.Stdenv.clock env) (Duration.of-seconds 5)
        (lambda ((u : unit)) (body-text (Https.send (Https.Test.client echo-length) (text-request ["a" "b"])))))
      ((Some s) (= s "3"))
      (None false))))

(test-io "content-type is visible once through header? and header-all"
  (lambda ((env : Eio.env))
    (match (Https.send (Https.Test.client echo-length) (text-request ["x"]))
      ((Outcome.Done r)
       (and
         (match (Https.header? r "content-type") ((Some v) (Req.starts-with? v "text/plain")) (None false))
         (= (List.length (Https.header-all r "Content-Type")) 1)))
      (_ false))))

(test "header names keep send order with the trace header last"
  (= (Https.Test.header-names (text-request ["x"]))
     ["host" "user-agent" "accept-encoding" "connection" "content-length" "content-type" "x-trace"]))

(fn big-int ((r : Web.request)) : Web.response
  (Web.respond 200 "application/json" "{\"results\":[{\"n\":123456789012345678901234567890}]}"))

(test-io "a text POST through the installed test client: Basic refuses a big int"
  (lambda ((env : Eio.env))
    (let ((u (Https.Test.install big-int)))
      (match (Https.client-of-net (Eio.Stdenv.net env))
        ((Ok c)
         (match (Https.send c (text-request ["x"]))
           ((Outcome.Done r) (Result.is_error (Yojson.Basic.from-string (Req.unchecked (Https.body-of r)))))
           (_ false)))
        ((Error _) false)))))
