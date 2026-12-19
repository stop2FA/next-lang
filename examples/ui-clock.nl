(type world
  (record (now : (option Ui.now))))

(type msg
  (| (Tick Ui.now)))

(fn pad2 ((n : int)) : string
  (if (and (<= 0 n) (< n 10)) (^ "0" (Int.to_string n)) (Int.to_string n)))

(fn hms ((s : int)) : string
  (let ((t (if (< s 0) 0 s)))
    (String.concat ":" [(pad2 (/ t 3600)) (pad2 (mod (/ t 60) 60)) (pad2 (mod t 60))])))

(fn offset-text ((d : Duration.t)) : string
  (if (Duration.longer? (Duration.abs d) (Duration.of-days 1))
    "?"
    (let ((a (Duration.to-seconds (Duration.abs d))))
      (^ (if (Duration.negative? d) "-" "+")
        (^ (pad2 (/ a 3600)) (^ ":" (pad2 (mod (/ a 60) 60))))))))

(fn wall ((d : (Datetime.t z))) : string
  (String.concat ""
    [(Date.to-string (Datetime.date d))
     " "
     (pad2 (Datetime.hour d))
     ":"
     (pad2 (Datetime.minute d))
     ":"
     (pad2 (Datetime.second d))
     " "
     (offset-text (Datetime.offset d))]))

(fn weekday-name ((w : Date.weekday)) : string
  (match w
    (Date.Mon "Monday")
    (Date.Tue "Tuesday")
    (Date.Wed "Wednesday")
    (Date.Thu "Thursday")
    (Date.Fri "Friday")
    (Date.Sat "Saturday")
    (Date.Sun "Sunday")))

(fn until-midnight ((z : (Tz.t k)) (now : Instant.t)) : Duration.t
  (Instant.diff (Datetime.start-of-day z (Date.add-days (Datetime.date (Datetime.in-zone z now)) 1))
    now))

(fn line ((id : string) (s : string)) : (Ui.node msg)
  (Ui.el "p" [(Ui.id id)] [(Ui.text s)]))

(fn elsewhere ((id : string) (name : string) (z : (option (Tz.t Tz.zoned))) (now : Instant.t)) :
  (Ui.node msg)
  (line id
    (^ name (^ ": " (match z ((Some z) (wall (Datetime.in-zone z now))) (None "unknown zone"))))))

(fn view
  ((local : (Tz.t k))
   (central : (option (Tz.t Tz.zoned)))
   (tokyo : (option (Tz.t Tz.zoned)))
   (w : world))
  :
  (Ui.node msg)
  (match (. w now)
    (None (Ui.el "div" [(Ui.id "clock")] [(line "local" "waiting for the clock")]))
    ((Some t)
     (let ((now (Ui.instant t)))
       (let ((here (Datetime.in-zone local now)))
         (Ui.el "div"
           [(Ui.id "clock")]
           [(line "local" (^ (Tz.name local) (^ ": " (wall here))))
            (line "weekday" (weekday-name (Datetime.weekday here)))
            (elsewhere "central" "America/Chicago" central now)
            (elsewhere "tokyo" "Asia/Tokyo" tokyo now)
            (line "midnight"
              (^ "next midnight in " (hms (Duration.to-seconds (until-midnight local now)))))]))))))

(fn update ((_ : world) (m : msg)) : (tuple world (list (Ui.fx msg)))
  (match m
    ((Tick t) (tuple {now (Some t)} []))))

(fn subs ((_ : world)) : (list (Ui.sub msg))
  [(Ui.every 1000 (lambda ((t : Ui.now)) (Tick t)))])

(fn program
  ((local : (Tz.t k)) (central : (option (Tz.t Tz.zoned))) (tokyo : (option (Tz.t Tz.zoned))))
  :
  (Ui.program world msg)
  (Ui.make ~init:
    (lambda ((_ : unit)) (tuple {now None} []))
    ~update:
    update
    ~view:
    (lambda ((w : world)) (view local central tokyo w))
    ~subs:
    subs))

(fn has? ((hay : string) (needle : string)) : bool
  (Req.contains? (Req.of-string hay) needle))

(fn cst ((_ : unit)) : (option (Tz.t Tz.zoned))
  (Tz.of-posix? "CST6CDT,M3.2.0,M11.1.0"))

(fn jst ((_ : unit)) : (option (Tz.t Tz.zoned))
  (Tz.of-posix? "JST-9"))

(fn ticked
  ((local : (Tz.t k)) (central : (option (Tz.t Tz.zoned))) (tokyo : (option (Tz.t Tz.zoned))))
  :
  string
  (let ((t0 (Ui.Test.start (program local central tokyo))))
    (let ((t1 (Ui.Test.tick t0 1000))) (let ((h (Ui.Test.html t1))) (do (Ui.Test.stop t1) h)))))

(test "before the first tick the page waits for the clock"
  (let ((t0 (Ui.Test.start (program Tz.utc-zone (cst ()) (jst ())))))
    (let ((h (Ui.Test.html t0))) (do (Ui.Test.stop t0) (has? h "waiting for the clock")))))

(test "one tick in: the local wall time, the weekday, both zones and the countdown"
  (match (cst ())
    ((Some z)
     (let ((h (ticked z (cst ()) (jst ()))))
       (and (has? h "2026-11-08 18:00:01 -06:00")
         (has? h "Sunday")
         (has? h "America/Chicago: 2026-11-08 18:00:01 -06:00")
         (has? h "Asia/Tokyo: 2026-11-09 09:00:01 +09:00")
         (has? h "next midnight in 05:59:59"))))
    (None false)))

(test "a half-hour zone counts down to its own midnight"
  (match (Tz.fixed? 19800)
    ((Some z)
     (let ((h (ticked z (cst ()) (jst ()))))
       (and (has? h "2026-11-09 05:30:01 +05:30") (has? h "next midnight in 18:29:59"))))
    (None false)))

(test "a zone the browser does not know is shown as unknown"
  (has? (ticked Tz.utc-zone None (jst ())) "America/Chicago: unknown zone"))

(test "the countdown follows the clock"
  (let ((t0 (Ui.Test.start (program Tz.utc-zone (cst ()) (jst ())))))
    (let ((t1 (Ui.Test.tick t0 3000)))
      (let ((h (Ui.Test.html t1)))
        (do (Ui.Test.stop t1)
          (and (has? h "UTC: 2026-11-09 00:00:03 +00:00") (has? h "next midnight in 23:59:57")))))))

(fn main ((env : Eio.env)) : unit
  (match (cst ())
    ((Some z) (Eio.Flow.copy_string (^ (ticked z (cst ()) (jst ())) "\n") (Eio.Stdenv.stdout env)))
    (None (Eio.Flow.copy_string "no zone\n" (Eio.Stdenv.stdout env)))))
