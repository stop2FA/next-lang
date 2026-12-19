(val api : Https.origin
  (Https.with-quota (Https.origin "https://api.example.test") (Quota.make ~limit:2) 1))

(fn summary-path? ((r : Web.request)) : bool
  (match (List.map Req.unchecked (Web.path-of r))
    (["v1" "notes" "summary"] true)
    (_ false)))

(fn answer ((r : Web.request)) : Web.response
  (match (Web.method-of r)
    (Web.Post
     (if (summary-path? r)
       (Web.json 200 "{\"items\":[{\"note\":{\"text\":\"hi\"}}]}")
       (Web.empty 404)))
    (_ (Web.empty 404))))

(val ask : Https.request
  (Https.with-bearer (Secret.of-string (String.make 1 'k'))
    (Https.post api ["v1" "notes" "summary"] ~content_type:"application/json"
      "{\"notes\":[{\"id\":1,\"text\":\"hello\"}]}")))

(fn field? ((k : string) (j : Req.json)) : (option Req.json)
  (match (Req.view-json j) ((Req.Assoc kv) (Req.member? k kv)) (_ None)))

(fn first? ((j : Req.json)) : (option Req.json)
  (match (Req.view-json j) ((Req.List (:: x _)) (Some x)) (_ None)))

(fn content? ((resp : Https.response)) : (option string)
  (match (Req.json? (Https.body-of resp))
    ((Some j)
     (match (Option.bind (Option.bind (Option.bind (field? "items" j) first?) (field? "note")) (field? "text"))
       ((Some c) (match (Req.view-json c) ((Req.String s) (Some (Req.unchecked s))) (_ None)))
       (None None)))
    (None None)))

(fn said ((o : (Outcome.t Https.response Https.error))) : string
  (match o
    ((Outcome.Done r) (match (content? r) ((Some s) s) (None (^ "status " (Int.to_string (Https.status-of r))))))
    ((Outcome.Refused Https.Quota-exhausted) "refused quota")
    ((Outcome.Refused _) "refused other")
    ((Outcome.Unknown _) "unknown")))

(test-io "two calls answer hi, the third is refused by the quota"
  (lambda ((env : Eio.env))
    (let ((c (Https.Test.client answer)))
      (let ((a (said (Https.send c ask)))
            (b (said (Https.send c ask)))
            (z (Https.send c ask)))
        (and (= a "hi") (= b "hi")
          (match z ((Outcome.Refused Https.Quota-exhausted) true) (_ false)))))))

(test-io "a wrong path is a Done 404, not an error"
  (lambda ((env : Eio.env))
    (let ((c (Https.Test.client answer))
          (r (Https.post (Https.origin "https://api.example.test") ["v1" "other"] ~content_type:"application/json" "{}")))
      (= (said (Https.send c r)) "status 404"))))

(test "the request line of the summary call"
  (= (Https.Test.request-line ask) "POST /v1/notes/summary HTTP/1.1"))

(test "two bearers leave one authorization field"
  (= (List.length
       (List.filter (lambda ((n : string)) (= n "authorization"))
         (Https.Test.header-names (Https.with-bearer (Secret.of-string (String.make 2 'k')) ask))))
     1))
