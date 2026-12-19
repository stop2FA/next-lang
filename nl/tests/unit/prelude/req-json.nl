(type inner (record (x : Req.text)) (derive of-req-json))
(type order
  (record (qty : Req.text) (n : int) (ok : bool) (sub : inner) (px : Decimal.cents)
    (note : string (opaque) (default "none")))
  (derive of-req-json))
(type t (| A (B Req.text)) (derive of-req-json))

(fn body ((s : string)) : (option Req.json) (Req.json? (Req.of-string s)))

(fn order-of ((s : string)) : (result order (| (Json_error string)))
  (match (body s) ((Some j) (order-of-req-json j)) (None (Error (Json_error "not json")))))

(fn t-of ((s : string)) : (result t (| (Json_error string)))
  (match (body s) ((Some j) (t-of-req-json j)) (None (Error (Json_error "not json")))))

(fn err-of ((r : (result order (| (Json_error string))))) : string
  (match r ((Ok _) "ok") ((Error (Json_error m)) m)))

(test "malformed body is None" (match (body "{") (None true) ((Some _) false)))
(test "record decodes"
  (match (order-of "{\"qty\":\"3\",\"n\":2,\"ok\":true,\"sub\":{\"x\":\"y\"},\"px\":\"12.34\",\"note\":\"ignored\"}")
    ((Ok o)
     (if (Req.equal? (. o qty) "3")
       (if (= (. o n) 2)
         (if (. o ok) (if (Req.equal? (. (. o sub) x) "y") (if (= (. o px) 1234) (= (. o note) "none") false) false) false)
         false)
       false))
    ((Error _) false)))
(test "missing key"
  (= (err-of (order-of "{\"qty\":\"3\",\"n\":2,\"ok\":true,\"px\":\"1\"}")) "order: missing field sub"))
(test "wrong type"
  (= (err-of (order-of "{\"qty\":3,\"n\":2,\"ok\":true,\"sub\":{\"x\":\"y\"},\"px\":\"1\"}")) "expected string"))
(test "decimal hook refuses nan"
  (= (err-of (order-of "{\"qty\":\"3\",\"n\":2,\"ok\":true,\"sub\":{\"x\":\"y\"},\"px\":\"nan\"}"))
     "expected a decimal with at most 2 fraction digits"))
(test "variant decodes"
  (match (t-of "[\"B\",\"x\"]") ((Ok (B s)) (Req.equal? s "x")) (_ false)))
(test "nullary constructor" (match (t-of "[\"A\"]") ((Ok A) true) (_ false)))
(test "unknown constructor carries no tag"
  (match (t-of "[\"C\"]") ((Error (Json_error m)) (= m "t: unknown constructor")) (_ false)))
