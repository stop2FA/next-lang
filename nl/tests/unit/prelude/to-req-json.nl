(type item
  (record (title : Req.text) (n : int) (done : bool) (due : Date.t) (owner : Req.text (key "session.user")))
  (derive to-req-json of-req-json eq))
(type reply (| (Todos (list item)) (Created int) (Done int) Stale (Failed Req.text Req.text)) (derive to-req-json of-req-json eq))

(type status (| (Open (key "open")) (Closed (key "closed")) (Blocked int (key "blocked")) (Unknown Req.text))
  (derive to-req-json of-req-json eq))
(type misc
  (record (f : float) (o : (option int)) (p : (tuple int Req.text)) (r : (result int Req.text)) (u : unit)
    (a : (array bool)) (at : Instant.t) (d : Duration.t) (w : Date.weekday) (px : Decimal.cents) (pl : Decimal.pnl)
    (skip : int (opaque) (default 7)))
  (derive to-req-json of-req-json eq))
(type (box a) (record (inner : a) (more : (list a))) (derive to-req-json of-req-json eq))
(type ints (box int) (derive to-req-json of-req-json eq))

(fn txt ((s : string)) : Req.text (Req.of-string s))
(fn day ((n : int)) : Date.t (Date.of-epoch-days n))

(fn item-txt ((v : item)) : Req.text (Req.json-out-text (item-to-req-json v)))
(fn reply-txt ((v : reply)) : Req.text (Req.json-out-text (reply-to-req-json v)))
(fn status-txt ((v : status)) : Req.text (Req.json-out-text (status-to-req-json v)))
(fn misc-txt ((v : misc)) : Req.text (Req.json-out-text (misc-to-req-json v)))
(fn ints-txt ((v : ints)) : Req.text (Req.json-out-text (ints-to-req-json v)))

(fn back-reply ((r : reply)) : bool
  (match (Req.json? (reply-txt r))
    ((Some j) (match (reply-of-req-json j) ((Ok r2) (equal-reply r r2)) (_ false)))
    (None false)))

(fn back-status ((s : status)) : bool
  (match (Req.json? (status-txt s))
    ((Some j) (match (status-of-req-json j) ((Ok s2) (equal-status s s2)) (_ false)))
    (None false)))

(fn back-misc ((m : misc)) : bool
  (match (Req.json? (misc-txt m))
    ((Some j) (match (misc-of-req-json j) ((Ok m2) (equal-misc m m2)) (_ false)))
    (None false)))

(fn back-ints ((b : ints)) : bool
  (match (Req.json? (ints-txt b))
    ((Some j) (match (ints-of-req-json j) ((Ok b2) (equal-ints b b2)) (_ false)))
    (None false)))

(val one : item {title (txt "milk \"2%\"\n\\ <b>") n 3 done false due (day 20000) owner (txt "ana")})
(val two : item {title (txt "\t\u{1}caf\u{e9} \u{1F600}") n -2147483648 done true due (day -1) owner (txt "")})

(test "Todos" (and (back-reply (Todos [one two])) (back-reply (Todos []))))
(test "Created and Done" (and (back-reply (Created 7)) (back-reply (Done -1)) (back-reply (Created 4611686018427387903))))
(test "Stale is [\"Stale\"]" (and (back-reply Stale) (Req.equal? (reply-txt Stale) "[\"Stale\"]")))
(test "Failed with request text" (back-reply (Failed (txt "bad-params") (txt "id: \"x\"\u{0}"))))
(test "record text, field order and the dotted key"
  (Req.equal? (item-txt one)
    "{\"title\":\"milk \\\"2%\\\"\\n\\\\ <b>\",\"n\":3,\"done\":false,\"due\":\"2024-10-04\",\"session.user\":\"ana\"}"))
(test "a control byte is \\u00XX" (Req.equal? (reply-txt (Failed (txt "\u{1}") (txt "\u{1f}"))) "[\"Failed\",\"\\u0001\",\"\\u001f\"]"))
(test "wire-enum: bare strings, a payload constructor, the Unknown arm"
  (and (Req.equal? (status-txt Open) "\"open\"")
       (Req.equal? (status-txt (Blocked 9)) "[\"blocked\",9]")
       (Req.equal? (status-txt (Unknown (txt "later"))) "\"later\"")
       (back-status Open) (back-status Closed) (back-status (Blocked 9)) (back-status (Unknown (txt "later")))))
(test "options, tuples, results, unit, arrays, floats and the prelude hooks"
  (let ((m {f 0.1 o None p (tuple 1 (txt "x")) r (Ok 2) u () a (Array.of_list [true false]) at (Instant.add Instant.epoch (Duration.of-ms 1500))
            d (Duration.of-seconds 90) w Date.Sat px 1234 pl -150 skip 7}))
    (and (back-misc m)
         (back-misc {m with f 1.0 o (Some 3) r (Error (txt "no"))})
         (back-misc {m with f -2.5e-300})
         (Req.equal? (misc-txt m)
           "{\"f\":0.1,\"o\":null,\"p\":[1,\"x\"],\"r\":[\"Ok\",2],\"u\":null,\"a\":[true,false],\"at\":\"1970-01-01T00:00:01.500Z\",\"d\":\"PT90S\",\"w\":\"Sat\",\"px\":\"12.34\",\"pl\":\"-1.50\"}"))))
(test "an opaque field is not written and decodes to its default"
  (match (Req.json? (misc-txt {f 0.0 o None p (tuple 0 (txt "")) r (Ok 0) u () a (Array.of_list []) at Instant.epoch d Duration.zero w Date.Mon px 0 pl 0 skip 99}))
    ((Some j) (match (misc-of-req-json j) ((Ok m) (= (. m skip) 7)) (_ false)))
    (None false)))
(test "a type parameter and an alias" (and (back-ints {inner 1 more [2 3]}) (back-ints {inner 0 more []})))

(type raw (record (body : Req.json)) (derive to-req-json))
(test "a Req.json field is written back as strict JSON"
  (match (Req.json? (txt "{ \"a\" : [1, 2.5, \"x\\u0001\", null, true, {}] , \"b\": 123456789012345678901234567890 }"))
    ((Some j) (Req.equal? (Req.json-out-text (raw-to-req-json {body j}))
                "{\"body\":{\"a\":[1,2.5,\"x\\u0001\",null,true,{}],\"b\":123456789012345678901234567890}}"))
    (None false)))
(test "Req.json? refuses NaN, the infinities, tuples, variants and comments"
  (and (Option.is_none (Req.json? (txt "NaN"))) (Option.is_none (Req.json? (txt "[Infinity]")))
       (Option.is_none (Req.json? (txt "{\"x\":-Infinity}"))) (Option.is_none (Req.json? (txt "(1, 2)")))
       (Option.is_none (Req.json? (txt "<\"A\">"))) (Option.is_none (Req.json? (txt "[1 /* c */]")))))
