(type status (| (Open (key "open")) (Closed (key "closed")) Later) (derive route-params eq))
(type q
  (record (id : int) (tags : (list Req.text) (key "t")) (on : Date.t) (st : status) (all : bool) (sts : (list status))
    (note : Req.text (opaque) (default (Req.of-string "-"))))
  (derive route-params eq))

(fn txt ((s : string)) : Req.text (Req.of-string s))
(fn texts ((l : (list string))) : (list Req.text) (List.map txt l))

(fn lookup ((kvs : (list (tuple string (list Req.text))))) : (-> string (list Req.text))
  (lambda ((k : string)) (match (List.assoc? k kvs) ((Some v) v) (None []))))

(val base : (list (tuple string (list Req.text)))
  [(tuple "id" (texts ["5"])) (tuple "t" (texts ["a" "b c"])) (tuple "on" (texts ["2026-11-14"])) (tuple "st" (texts ["open"]))
   (tuple "all" (texts ["true"])) (tuple "sts" [])])

(fn with-key ((k : string) (v : (list string))) : (list (tuple string (list Req.text)))
  (:: (tuple k (texts v)) (List.filter (lambda ((kv : (tuple string (list Req.text)))) (match kv ((tuple k2 _) (not (= k2 k))))) base)))

(fn err ((kvs : (list (tuple string (list Req.text))))) : string
  (match (Route.decode-params q-route-params (lookup kvs)) ((Ok _) "ok") ((Error m) m)))

(fn back ((v : q)) : bool
  (match (Route.decode-params q-route-params (lookup (Route.encode-params q-route-params v)))
    ((Ok v2) (equal-q v v2))
    ((Error _) false)))

(test "decodes, the opaque field from its default, a list in order"
  (match (Route.decode-params q-route-params (lookup base))
    ((Ok v)
     (and (= (. v id) 5) (= (List.length (. v tags)) 2) (Req.equal? (. v note) "-") (equal-status (. v st) Open) (. v all)
          (match (. v tags) ([a b] (and (Req.equal? a "a") (Req.equal? b "b c"))) (_ false))))
    ((Error _) false)))
(test "round trip" (match (Route.decode-params q-route-params (lookup base)) ((Ok v) (and (back v) (back {v with st Later sts [Closed Open] tags [] id -2147483648}))) ((Error _) false)))
(test "the encoder writes wire names and texts in field order"
  (match (Route.decode-params q-route-params (lookup base))
    ((Ok v)
     (= (List.map (lambda ((kv : (tuple string (list Req.text)))) (match kv ((tuple k vs) (tuple k (List.map Req.unchecked vs)))))
          (Route.encode-params q-route-params {v with sts [Later Closed]}))
        [(tuple "id" ["5"]) (tuple "t" ["a" "b c"]) (tuple "on" ["2026-11-14"]) (tuple "st" ["open"]) (tuple "all" ["true"]) (tuple "sts" ["Later" "closed"])]))
    ((Error _) false)))
(test "int: canonical, the browser's range"
  (and (= (err (with-key "id" ["2147483647"])) "ok") (= (err (with-key "id" ["-2147483648"])) "ok")
       (= (err (with-key "id" ["2147483648"])) "id: expected int") (= (err (with-key "id" ["-2147483649"])) "id: expected int")
       (= (err (with-key "id" ["007"])) "id: expected int") (= (err (with-key "id" ["-0"])) "id: expected int")
       (= (err (with-key "id" ["+5"])) "id: expected int") (= (err (with-key "id" ["5x"])) "id: expected int")
       (= (err (with-key "id" [""])) "id: expected int")))
(test "missing and repeated scalars"
  (and (= (err (with-key "id" [])) "id: missing") (= (err (with-key "id" ["1" "2"])) "id: repeated")))
(test "bool, date and enum gates name the field, not the text"
  (and (= (err (with-key "all" ["True"])) "all: expected bool")
       (= (err (with-key "on" ["2026-13-01"])) "on: expected date YYYY-MM-DD")
       (= (err (with-key "st" ["<script>"])) "st: expected status")
       (= (err (with-key "st" ["Open"])) "st: expected status")
       (= (err (with-key "sts" ["closed" "nope"])) "sts: expected status")))
