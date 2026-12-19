(fn transitions ((tz : (Tz.t z)) (at : Instant.t) (left : int)) : (list Instant.t)
  (decreases left)
  (if (<= left 0)
    []
    (let ((next (Instant.add at (Duration.of-hours 1))))
      (if (Duration.equal-t (Datetime.offset (Datetime.in-zone tz at)) (Datetime.offset (Datetime.in-zone tz next)))
        (transitions tz next (- left 1))
        (:: next (transitions tz next (- left 1)))))))

(fn agree ((a : (Tz.t z)) (b : (Tz.t z)) (at : Instant.t) (left : int)) : bool
  (decreases left)
  (if (<= left 0)
    true
    (and (Duration.equal-t (Datetime.offset (Datetime.in-zone a at)) (Datetime.offset (Datetime.in-zone b at)))
         (agree a b (Instant.add at (Duration.of-hours 1)) (- left 1)))))

(fn at ((s : string)) : Instant.t (match (Instant.parse? s) ((Some i) i) (None Instant.epoch)))

(fn day ((s : string)) : Date.t (match (Date.parse? s) ((Some d) d) (None (Date.of-epoch-days 0))))

(val hours-2026 : int (* 365 24))

(fn transition-lines ((tz : (Tz.t z))) : (list string)
  (List.map (lambda ((i : Instant.t)) (^ "transition: " (^ (Instant.to-string i) (^ " " (Datetime.to-rfc3339 (Datetime.in-zone tz i))))))
    (transitions tz (at "2026-01-01T00:00:00Z") hours-2026)))

(fn day-length ((tz : (Tz.t z)) (s : string)) : string
  (let ((d (day s)))
    (^ "day " (^ s (^ ": " (Duration.to-string (Instant.diff (Datetime.start-of-day tz (Date.add-days d 1)) (Datetime.start-of-day tz d))))))))

(fn weekday-name ((w : Date.weekday)) : string
  (match w (Date.Mon "Mon") (Date.Tue "Tue") (Date.Wed "Wed") (Date.Thu "Thu") (Date.Fri "Fri") (Date.Sat "Sat") (Date.Sun "Sun")))

(fn piece ((p : (tuple Date.t Duration.t))) : string
  (match p ((tuple d len) (^ (Date.to-string d) (^ " " (Duration.to-string len))))))

(fn conversions ((zone : (Tz.t z))) : (list string)
  (let ((i (at "2026-12-01T03:00:00Z")))
    [(^ "chicago: " (Datetime.to-rfc3339 (Datetime.in-zone zone i)))
     (^ "basic: " (Datetime.to-basic (Datetime.in-utc i)))
     (^ "weekday: " (weekday-name (Datetime.weekday (Datetime.in-zone zone i))))
     (^ "date: " (Date.to-string (Datetime.date (Datetime.in-zone zone i))))
     (match (Tz.fixed? 19800) ((Some k) (^ (Tz.name k) (^ ": " (Datetime.to-rfc3339 (Datetime.in-zone k i))))) (None "fixed: none"))
     (day-length zone "2026-03-08")
     (day-length zone "2026-11-01")
     (^ "split: " (String.concat ", " (List.map piece (Datetime.split-days zone (at "2026-11-01T04:30:00Z") (at "2026-11-01T06:30:00Z")))))
     (match (Date.iso-week (day "2027-01-01")) ((tuple y w) (^ "iso-week: " (^ (Int.to_string y) (^ "-W" (Int.to_string w))))))
     (^ "clamped: " (Date.to-string (Date.add-months-clamped (day "2026-01-31") 1)))
     (match (Duration.parse? "PT90.5S") ((Some d) (^ "duration: " (Duration.to-string d))) (None "duration: none"))]))

