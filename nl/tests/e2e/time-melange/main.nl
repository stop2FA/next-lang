(fn instant-of ((s : string)) : Instant.t (match (Instant.parse? s) ((Some i) i) (None Instant.epoch)))

(fn day ((y : int) (m : int) (d : int)) : Date.t (match (Date.of-ymd? y m d) ((Some x) x) (None (Date.of-epoch-days 0))))

(fn pad2 ((n : int)) : string (if (and (<= 0 n) (< n 10)) (^ "0" (Int.to_string n)) (Int.to_string n)))

(fn offset-text ((d : Duration.t)) : string
  (if (Duration.longer? (Duration.abs d) (Duration.of-days 1))
    "out of range"
    (let ((a (Duration.to-seconds (Duration.abs d))))
      (^ (if (Duration.negative? d) "-" "+") (^ (pad2 (/ a 3600)) (^ ":" (pad2 (mod (/ a 60) 60))))))))

(fn fields ((d : (Datetime.t z))) : string
  (String.concat ""
    [(Int.to_string (Datetime.year d)) "-" (pad2 (Datetime.month d)) "-" (pad2 (Datetime.day d)) " " (pad2 (Datetime.hour d)) ":"
     (pad2 (Datetime.minute d)) ":" (pad2 (Datetime.second d)) " " (offset-text (Datetime.offset d))]))

(fn resolved-text ((r : (option Datetime.resolved))) : string
  (match r
    (None "none")
    ((Some (Datetime.Exact i)) (^ "exact " (Instant.to-string i)))
    ((Some (Datetime.Fold a _)) (^ "fold earliest " (Instant.to-string a)))
    ((Some (Datetime.Gap i)) (^ "gap " (Instant.to-string i)))))

(fn piece ((p : (tuple Date.t Duration.t))) : string
  (match p ((tuple d len) (^ "split " (^ (Date.to-string d) (^ " " (Int.to_string (/ (Duration.to-seconds len) 3600))))))))

(fn yn ((b : bool)) : string (if b "yes" "no"))

(fn opt-int ((o : (option int))) : string (match o ((Some n) (^ "some " (Int.to_string n))) (None "none")))

(fn report ((z : (Tz.t k))) : (list string)
  (let ((i (instant-of "2026-03-08T07:30:00Z")) (d (day 2026 3 8)))
    (List.concat
      [[(^ "zone " (Tz.name z))
        (^ "instant " (Instant.to-string i))
        (^ "in-zone " (fields (Datetime.in-zone z i)))
        (^ "civil 2026-03-08 02:30:00 " (resolved-text (Datetime.of-civil? z d 2 30 0)))
        (^ "civil 2026-11-01 01:30:00 " (resolved-text (Datetime.of-civil? z (day 2026 11 1) 1 30 0)))
        (^ "start-of-day 2026-03-08 " (Instant.to-string (Datetime.start-of-day z d)))]
       (List.map piece (Datetime.split-days z (Datetime.start-of-day z d) (Datetime.start-of-day z (day 2026 3 10))))
       [(match (Duration.parse? "PT1.5S")
          ((Some x) (^ "duration " (^ (Duration.to-string x) (^ " ms " (Int.to_string (Duration.to-ms x))))))
          (None "duration none"))
        (^ "clamped 2026-01-31 +1 " (Date.to-string (Date.add-months-clamped (day 2026 1 31) 1)))
        (match (Decimal.parse-cents? "1234.56") ((Some c) (^ "cents " (Decimal.to-string-cents c))) (None "cents none"))
        (^ "div-floor 1000 3 " (Int.to_string (Decimal.div-floor 1000 3)))
        (^ "mul-div-floor 123456 7 100 " (opt-int (Decimal.mul-div-floor 123456 7 100)))
        (^ "idem abc " (Idem.to-text (Idem.of-parts ["abc"])))
        (^ "idem a b\\x1fc " (Idem.to-text (Idem.of-parts ["a" "b\x1fc"])))]
       (let ((p (instant-of "1969-12-31T23:59:59.5Z")))
         [(^ "pre-1970 " (Instant.to-string p))
          (^ "pre-1970 in-zone " (fields (Datetime.in-zone z p)))])
       [(^ "civil 1965-07-01 12:00:00 " (resolved-text (Datetime.of-civil? z (day 1965 7 1) 12 0 0)))
        (match (Duration.parse? "-PT1.5S")
          ((Some x) (^ "duration " (^ (Duration.to-string x) (^ " ms " (Int.to_string (Duration.to-ms x))))))
          (None "duration none"))
        (match (Decimal.parse-pnl? "-12.34") ((Some p) (^ "pnl " (Decimal.to-string-pnl p))) (None "pnl none"))
        (^ "div-floor -7 2 " (Int.to_string (Decimal.div-floor -7 2)))
        (^ "within 1h: 30d " (^ (yn (Instant.within? Instant.epoch (Instant.add Instant.epoch (Duration.of-days 30)) (Duration.of-hours 1)))
            (^ ", 49.7d " (^ (yn (Instant.within? Instant.epoch (Instant.add Instant.epoch (Duration.of-seconds 4294967)) (Duration.of-hours 1)))
              (^ ", 59m " (yn (Instant.within? (Instant.add Instant.epoch (Duration.of-minutes 59)) Instant.epoch (Duration.of-hours 1))))))))]])))

(fn lines ((_ : unit)) : (list string)
  (match (Tz.of-posix? "CST6CDT,M3.2.0,M11.1.0") ((Some z) (report z)) (None ["zone none"])))

(type priced (record (at : Instant.t) (price : Decimal.cents)) (derive of-req-json))

(fn decoded ((_ : unit)) : string
  (match (Req.json? (Req.of-string "{\"at\":\"2026-03-29T00:30:00Z\",\"price\":\"12.34\"}"))
    (None "decoded bad json")
    ((Some j)
     (match (priced-of-req-json j)
       ((Error (Json_error m)) (^ "decoded error " m))
       ((Ok p) (^ "decoded " (^ (Instant.to-string (. p at)) (^ " " (Decimal.to-string-cents (. p price))))))))))

(fn offset-at ((z : (option (Tz.t Tz.zoned))) (s : string)) : string
  (match z
    (None (^ "central " (^ s " none")))
    ((Some z) (^ "central " (^ s (^ " " (Int.to_string (Duration.to-seconds (Datetime.offset (Datetime.in-zone z (instant-of s)))))))))))

(fn zone-text ((typed : string) (z : (option (Tz.t Tz.zoned)))) : string
  (match z ((Some z) (^ "zone? " (^ typed (^ " " (Tz.name z))))) (None (^ "zone? " (^ typed " none")))))

(fn extra ((central : (option (Tz.t Tz.zoned))) (lower : (option (Tz.t Tz.zoned))) (unknown : (option (Tz.t Tz.zoned)))
           (now : (option Ui.now))) : (list string)
  [(^ "mul-div-floor 2147483647 2147483647 1 " (opt-int (Decimal.mul-div-floor 2147483647 2147483647 1)))
   (zone-text "america/chicago" lower)
   (zone-text "Not/AZone" unknown)
   (offset-at central "2026-01-15T12:00:00Z")
   (offset-at central "2026-07-15T12:00:00Z")
   (offset-at central "2026-03-08T07:59:59Z")
   (offset-at central "2026-03-08T08:00:00Z")
   (match now ((Some t) (^ "clock " (Instant.to-string (Ui.instant t)))) (None "clock none"))
   (decoded ())
   (^ "to-ms 30d " (Int.to_string (Duration.to-ms (Duration.of-days 30))))])

(type world
  (record (central : (option (Tz.t Tz.zoned))) (lower : (option (Tz.t Tz.zoned))) (unknown : (option (Tz.t Tz.zoned)))
          (now : (option Ui.now))))

(type msg (| (Tick Ui.now)))

(fn update ((w : world) (m : msg)) : (tuple world (list (Ui.fx msg)))
  (match m ((Tick t) (tuple {w with now (Some t)} []))))

(fn view ((w : world)) : (Ui.node msg)
  (Ui.el "pre" [(Ui.id "report")]
    (List.map (lambda ((l : string)) (Ui.text l)) (List.concat [(lines ()) (extra (. w central) (. w lower) (. w unknown) (. w now))]))))

(fn subs ((w : world)) : (list (Ui.sub msg))
  (match (. w now) (None [(Ui.every 1000 (lambda ((t : Ui.now)) (Tick t)))]) ((Some _) [])))

(fn main ((env : Ui.env)) : unit
  (let ((central (Ui.zone? env "America/Chicago")) (lower (Ui.zone? env "america/chicago")) (unknown (Ui.zone? env "Not/AZone")))
    (Ui.run env
      (Ui.make ~init:(lambda ((_ : unit)) (tuple {central central lower lower unknown unknown now None} [])) ~update:update ~view:view
        ~subs:subs))))
