(type event
  (record (title : string) (start : Instant.t) (stop : Instant.t))
  (derive yojson eq))

(fn gcal-dates ((e : event)) : string
  (^ (Datetime.to-basic (Datetime.in-utc (. e start)))
    (^ "/" (Datetime.to-basic (Datetime.in-utc (. e stop))))))

(fn input-value ((tz : (Tz.t z)) (i : Instant.t)) : string
  (Datetime.to-local-input (Datetime.in-zone tz i)))

(type input-error
  (| (Twice Instant.t Instant.t) (Skipped Instant.t) (Unreadable string)))

(fn of-input ((tz : (Tz.t z)) (s : string)) : (result Instant.t input-error)
  (match (Datetime.of-local-input? tz s)
    ((Some (Datetime.Exact i)) (Ok i))
    ((Some (Datetime.Fold a b)) (Error (Twice a b)))
    ((Some (Datetime.Gap i)) (Error (Skipped i)))
    (None (Error (Unreadable s)))))

(fn explain ((tz : (Tz.t z)) (s : string) (e : input-error)) : string
  (match e
    ((Twice a b)
     (^ s
       (^ " occurs twice: "
         (^ (Datetime.to-rfc3339 (Datetime.in-zone tz a))
           (^ " or " (Datetime.to-rfc3339 (Datetime.in-zone tz b)))))))
    ((Skipped i) (^ s (^ " does not exist on this day; did you mean " (input-value tz i))))
    ((Unreadable _) (^ s " is not a date and time"))))

(fn gcal-link ((e : event)) : (option Url.t)
  (match (Url.of-string? "https://calendar.google.com/calendar/render?action=TEMPLATE")
    ((Some u) (Some (Url.with-param (Url.with-param u "text" (. e title)) "dates" (gcal-dates e))))
    (None None)))

(val pacific : (option (Tz.t Tz.zoned))
  (Tz.of-posix? "PST8PDT,M3.2.0,M11.1.0"))

(fn refusal ((tz : (Tz.t z)) (s : string)) : string
  (match (of-input tz s)
    ((Ok _) "")
    ((Error e) (explain tz s e))))

(fn dinner ((tz : (Tz.t z))) : (option event)
  (match (tuple (of-input tz "2026-11-30T19:00") (of-input tz "2026-11-30T21:00"))
    ((tuple (Ok a) (Ok b)) (Some {title "dinner at 7" start a stop b}))
    (_ None)))

(test "19:00 PST on 30 Nov 2026 is 03:00Z on 1 Dec"
  (match pacific
    ((Some tz)
     (match (dinner tz)
       ((Some e) (= (gcal-dates e) "20261201T030000Z/20261201T050000Z"))
       (None false)))
    (None false)))

(test "the link carries the UTC dates and the encoded title"
  (match pacific
    ((Some tz)
     (match (dinner tz)
       ((Some e)
        (match (gcal-link e)
          ((Some u)
           (= (Url.to-string u)
             "https://calendar.google.com/calendar/render?action=TEMPLATE&text=dinner%20at%207&dates=20261201T030000Z%2F20261201T050000Z"))
          (None false)))
       (None false)))
    (None false)))

(test "the input value uses the instant's own offset, not now's, and round-trips"
  (match pacific
    ((Some tz)
     (match (dinner tz)
       ((Some e)
        (let ((shown (input-value tz (. e start))))
          (and (= shown "2026-11-30T19:00")
            (match (of-input tz shown)
              ((Ok i) (Instant.equal-t i (. e start)))
              ((Error _) false)))))
       (None false)))
    (None false)))

(test "2026-03-08T02:30 is skipped by the spring-forward change"
  (match pacific
    ((Some tz)
     (and (match (Datetime.of-local-input? tz "2026-03-08T02:30")
            ((Some (Datetime.Gap _)) true)
            (_ false))
       (= (refusal tz "2026-03-08T02:30")
         "2026-03-08T02:30 does not exist on this day; did you mean 2026-03-08T03:30")))
    (None false)))

(test "2026-11-01T01:30 occurs twice"
  (match pacific
    ((Some tz)
     (and (match (Datetime.of-local-input? tz "2026-11-01T01:30")
            ((Some (Datetime.Fold _ _)) true)
            (_ false))
       (= (refusal tz "2026-11-01T01:30")
         "2026-11-01T01:30 occurs twice: 2026-11-01T01:30:00-07:00 or 2026-11-01T01:30:00-08:00")))
    (None false)))

(test "the stored form carries the offset and round-trips"
  (match pacific
    ((Some tz)
     (match (dinner tz)
       ((Some e)
        (and
          (= (Yojson.Safe.to-string (event-to-yojson e))
            "{\"title\":\"dinner at 7\",\"start\":\"2026-12-01T03:00:00Z\",\"stop\":\"2026-12-01T05:00:00Z\"}")
          (match (event-of-yojson (event-to-yojson e))
            ((Ok e2) (equal-event e e2))
            ((Error _) false))))
       (None false)))
    (None false)))
