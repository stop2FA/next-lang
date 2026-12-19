(type xt (record (small : int) (big : int) (z : float) (amt : Decimal.cents)) (derive to-req-json of-req-json))

(fn pinned ((v : xt) (s : string)) : bool (Req.equal? (Req.json-out-text (xt-to-req-json v)) s))

(test "xt: within the browser's int" (pinned {small 2147483647 big -2147483648 z 0.5 amt 2147483647} "{\"small\":2147483647,\"big\":-2147483648,\"z\":0.5,\"amt\":\"21474836.47\"}"))
(test "xt: an int beyond 2^31-1" (pinned {small 1 big 2147483648 z 1.0 amt 0} "{\"small\":1,\"big\":2147483648,\"z\":1.0,\"amt\":\"0.00\"}"))
(test "xt: a 63-bit int" (pinned {small 1 big 4611686018427387903 z 1.0 amt 0} "{\"small\":1,\"big\":4611686018427387903,\"z\":1.0,\"amt\":\"0.00\"}"))
(test "xt: negative zero" (pinned {small 1 big 2 z -0.0 amt 0} "{\"small\":1,\"big\":2,\"z\":-0.0,\"amt\":\"0.00\"}"))
(test "xt: cents above melange's max_int" (pinned {small 1 big 2 z 1e-7 amt 2147483648} "{\"small\":1,\"big\":2,\"z\":1e-07,\"amt\":\"21474836.48\"}"))

(test "nonfinite: Req.json? refuses an overflowing number"
  (match (tuple (Req.json? (Req.of-string "[1e400]")) (Req.json? (Req.of-string "{\"a\":-1e400}")))
    ((tuple None None) true)
    (_ false)))
