(type sowing
  (| (Sown (key "sown")) (Pricked-out (key "pricked_out")) (Unknown Req.text))
  (derive of-req-json))

(fn body ((s : string)) : (option Req.json) (Req.json? (Req.of-string s)))

(fn sowing-of ((s : string)) : (result sowing (| (Json_error string)))
  (match (body s) ((Some x) (sowing-of-req-json x)) (None (Error (Json_error "not json")))))

(test "req-json decodes a key" (match (sowing-of "\"pricked_out\"") ((Ok Pricked-out) true) (_ false)))
(test "req-json unknown arm" (match (sowing-of "\"composted\"") ((Ok (Unknown t)) (Req.equal? t "composted")) (_ false)))
(test "req-json list form" (match (sowing-of "[\"sown\"]") ((Ok Sown) true) (_ false)))
(test "req-json unknown tag in list form" (match (sowing-of "[\"composted\"]") ((Ok (Unknown t)) (Req.equal? t "composted")) (_ false)))
(test "req-json non-string tag carries no request text"
  (match (sowing-of "5") ((Error (Json_error m)) (= m "sowing: expected constructor")) (_ false)))
