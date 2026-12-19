(type ev
  (record (at : Instant.t) (d : Date.t) (len : Duration.t))
  (derive show eq compare hash yojson sexp of-req-json gen))

(fn sample ((u : unit)) : (option ev)
  (match (Instant.parse? "2026-12-01T03:00:00.250Z")
    ((Some at)
     (match (Date.of-ymd? 2026 11 30)
       ((Some d) (Some {at at d d len (Duration.of-ms 90500)}))
       (None None)))
    (None None)))

(test "yojson round-trips"
  (match (sample ())
    ((Some e) (match (ev-of-yojson (ev-to-yojson e)) ((Ok e2) (equal-ev e e2)) ((Error _) false)))
    (None false)))
(test "sexp round-trips"
  (match (sample ())
    ((Some e) (match (ev-of-sexp (ev-to-sexp e)) ((Ok e2) (equal-ev e e2)) ((Error _) false)))
    (None false)))
(test "the wire form is RFC 3339 and PT…S"
  (match (sample ())
    ((Some e) (= (Yojson.Safe.to-string (ev-to-yojson e)) "{\"at\":\"2026-12-01T03:00:00.250Z\",\"d\":\"2026-11-30\",\"len\":\"PT90.500S\"}"))
    (None false)))
(test "a number is not an instant"
  (match (Yojson.Safe.from-string "{\"at\":1764558000,\"d\":\"2026-11-30\",\"len\":\"PT1S\"}")
    ((Ok j) (match (ev-of-yojson j) ((Ok _) false) ((Error _) true)))
    ((Error _) false)))
(test "compare orders by the instant first"
  (match (sample ())
    ((Some e) (< (compare-ev e {at (Instant.add (. e at) (Duration.of-seconds 1)) d (. e d) len (. e len)}) 0))
    (None false)))

(type slot
  (record (day : Date.weekday) (opens : int))
  (derive show eq compare hash yojson sexp of-req-json gen))

(fn slot-of ((s : string)) : (result slot string)
  (match (Yojson.Safe.from-string s)
    ((Ok j) (match (slot-of-yojson j) ((Ok v) (Ok v)) ((Error _) (Error "decode"))))
    ((Error _) (Error "json"))))

(fn slot-of-req ((s : string)) : bool
  (match (Req.json? (Req.of-string s))
    ((Some j) (match (slot-of-req-json j) ((Ok v) (equal-slot v {day Date.Tue opens 900})) ((Error _) false)))
    (None false)))

(test "a weekday record yojson round-trips"
  (let ((v {day Date.Sun opens 1000}))
    (match (slot-of-yojson (slot-to-yojson v)) ((Ok v2) (equal-slot v v2)) ((Error _) false))))
(test "a weekday record sexp round-trips"
  (let ((v {day Date.Mon opens 830}))
    (match (slot-of-sexp (slot-to-sexp v)) ((Ok v2) (equal-slot v v2)) ((Error _) false))))
(test "a weekday record decodes from a request body" (slot-of-req "{\"day\":\"Tue\",\"opens\":900}"))
(test "the weekday wire form is the bare string"
  (= (Yojson.Safe.to-string (slot-to-yojson {day Date.Wed opens 1})) "{\"day\":\"Wed\",\"opens\":1}"))
(test "a weekday decoder is exact-case and short-name only"
  (match (tuple (slot-of "{\"day\":\"mon\",\"opens\":1}") (slot-of "{\"day\":\"Monday\",\"opens\":1}") (slot-of "{\"day\":\"Mon\",\"opens\":1}"))
    ((tuple (Error _) (Error _) (Ok _)) true)
    (_ false)))
(test "weekdays compare Monday first" (< (compare-slot {day Date.Mon opens 9} {day Date.Sun opens 0}) 0))

(type grant (record (expires : Instant.t)) (derive yojson))
(fn load ((s : string)) : (option grant)
  (match (Yojson.Safe.from-string s)
    ((Ok j) (match (grant-of-yojson j) ((Ok g) (Some g)) ((Error _) None)))
    ((Error _) None)))
(fn reload ((s : string)) : bool
  (match (load s)
    ((Some g) (match (grant-of-yojson (grant-to-yojson g)) ((Ok _) true) ((Error _) false)))
    (None false)))
(test "a UTC sentinel survives a store/load cycle" (reload "{\"expires\":\"9999-12-31T23:59:59Z\"}"))
(test "a sentinel past 9999 in UTC is refused on the first load"
  (match (load "{\"expires\":\"9999-12-31T23:59:59-08:00\"}") ((Some _) false) (None true)))
