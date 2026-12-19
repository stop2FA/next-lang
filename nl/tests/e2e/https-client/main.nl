(val api : Https.origin
  (Https.with-quota (Https.origin "https://api.example.test") (Quota.make ~limit:2) 1))

(fn handle ((r : Web.request)) : Web.response
  (match (Web.method-of r)
    (Web.Get (Web.respond 200 "text/plain" (^ "tile " (Req.unchecked (Web.target-of r)))))
    (Web.Post (Web.respond 201 "application/json" (^ "{\"len\":" (^ (Int.to_string (Req.length (Web.body-of r))) "}"))))
    (_ (Web.empty 405))))

(fn error-name ((e : Https.error)) : string
  (match e
    ((Https.Dns _) "Dns")
    ((Https.Connect _) "Connect")
    ((Https.Tls _) "Tls")
    ((Https.Timeout _) "Timeout")
    ((Https.Too-large _) "Too-large")
    ((Https.Malformed _) "Malformed")
    ((Https.Closed _) "Closed")
    (Https.Quota-exhausted "Quota-exhausted")))

(fn show ((o : (Outcome.t Https.response Https.error))) : string
  (match o
    ((Outcome.Done r) (^ "Done " (^ (Int.to_string (Https.status-of r)) (^ " " (Req.unchecked (Https.body-of r))))))
    ((Outcome.Refused e) (^ "Refused " (error-name e)))
    ((Outcome.Unknown e) (^ "Unknown " (error-name e)))))

(fn main ((env : Eio.env)) : unit
  (let ((out (Eio.Stdenv.stdout env))
        (c (Https.Test.client handle))
        (tile (Https.with-param "v" "2" (Https.get api ["0" "0" "0.png"])))
        (chat (Https.post api ["v1" "chat"] ~content_type:"application/json" "{\"q\":\"hi\"}")))
    (let ((a (show (Https.send c tile)))
          (b (show (Https.send c chat)))
          (z (show (Https.send c tile)))
          (before (match (Https.client-of-net (Eio.Stdenv.net env)) ((Ok _) "client-of-net Ok") ((Error e) e)))
          (u (Https.Test.install handle))
          (after
            (match (Https.client-of-net (Eio.Stdenv.net env))
              ((Ok n) (show (Https.send n (Https.get (Https.origin "https://api.example.test") ["installed"]))))
              ((Error e) e))))
      (Eio.Flow.copy_string
        (String.concat "\n" [(Https.Test.request-line tile) (Https.Test.request-line chat) a b z before after ""])
        out))))
