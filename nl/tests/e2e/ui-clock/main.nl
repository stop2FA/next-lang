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

(fn main ((env : Ui.env)) : unit
  (let ((central (Ui.zone? env "America/Chicago")) (tokyo (Ui.zone? env "Asia/Tokyo")))
    (match (Ui.local-zone? env)
      ((Some z) (Ui.run env (program z central tokyo)))
      (None (Ui.run env (program Tz.utc-zone central tokyo))))))
