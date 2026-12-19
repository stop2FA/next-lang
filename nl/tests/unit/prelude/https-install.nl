(val api : Https.origin (Https.origin "https://api.example.test"))

(fn hello ((r : Web.request)) : Web.response (Web.respond 200 "text/plain" "hello"))

(fn before-install ((env : Eio.env)) : bool
  (match (Https.client-of-net (Eio.Stdenv.net env))
    ((Ok _) false)
    ((Error e) (= e "trust store: not installed (under test: call Https.Test.install)"))))

(fn after-install ((env : Eio.env)) : bool
  (do
    (Https.Test.install hello)
    (match (Https.client-of-net (Eio.Stdenv.net env))
      ((Ok c)
       (match (Https.send c (Https.get api ["x"]))
         ((Outcome.Done r) (and (= (Https.status-of r) 200) (= (Req.unchecked (Https.body-of r)) "hello")))
         (_ false)))
      ((Error _) false))))

(test-io "under the test mark, client-of-net is Error before Test.install and sends to the handler after it"
  (lambda ((env : Eio.env))
    (and (before-install env) (after-install env))))
