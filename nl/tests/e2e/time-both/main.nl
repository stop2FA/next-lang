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

(fn main ((env : Eio.env)) : unit
  (Eio.Flow.copy_string (^ (String.concat "\n" (lines ())) "\n") (Eio.Stdenv.stdout env)))
