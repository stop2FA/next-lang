(type pt (record (x : int) (y : int)) (derive yojson of-req-json eq))
(type reply (| A (N int) (P pt) (L (list int))) (derive yojson of-req-json eq))

(type status (| (Open (key "open")) (Closed (key "closed")) (Blocked int (key "blocked"))) (derive yojson of-req-json eq))

(fn body ((s : string)) : (option Req.json) (Req.json? (Req.of-string s)))

(fn back-reply ((r : reply)) : bool
  (match (body (Yojson.Safe.to-string (reply-to-yojson r)))
    ((Some j) (match (reply-of-req-json j) ((Ok r2) (= r r2)) (_ false)))
    (None false)))

(fn back-status ((s : status)) : bool
  (match (body (Yojson.Safe.to-string (status-to-yojson s)))
    ((Some j) (match (status-of-req-json j) ((Ok s2) (= s s2)) (_ false)))
    (None false)))

(test "nullary, plain variant: [\"A\"]"
  (and (= (Yojson.Safe.to-string (reply-to-yojson A)) "[\"A\"]") (back-reply A)))
(test "int payload" (and (back-reply (N 7)) (back-reply (N (- 0 3)))))
(test "record payload" (back-reply (P {x 1 y 2})))
(test "list payload" (and (back-reply (L [1 2 3])) (back-reply (L []))))
(test "wire-enum: bare string tag, and a payload constructor"
  (and (= (Yojson.Safe.to-string (status-to-yojson Open)) "\"open\"")
       (back-status Open) (back-status Closed) (back-status (Blocked 9))))
