(type action
  (| (Start Instant.t) (Tick Instant.t) (Stop Instant.t)))

(type state
  (record (running : (option Instant.t))
    (shown : Duration.t)
    (booked : (list (tuple Date.t Duration.t)))))

(val idle : state
  {running None shown Duration.zero booked []})

(fn book ((d : Date.t) (len : Duration.t) (rows : (list (tuple Date.t Duration.t)))) :
  (list (tuple Date.t Duration.t))
  (match rows
    ([] [(tuple d len)])
    ((:: (tuple d2 l2) rest)
     (if (Date.equal-t d d2)
       (:: (tuple d2 (Duration.add l2 len)) rest)
       (:: (tuple d2 l2) (book d len rest))))))

(fn book-all ((parts : (list (tuple Date.t Duration.t))) (rows : (list (tuple Date.t Duration.t))))
  :
  (list (tuple Date.t Duration.t))
  (match parts
    ([] rows)
    ((:: (tuple d len) rest) (book-all rest (book d len rows)))))

(fn step ((tz : (Tz.t z)) (s : state) (a : action)) : state
  (match (tuple (. s running) a)
    ((tuple None (Start at)) {running (Some at) shown Duration.zero booked (. s booked)})
    ((tuple (Some started) (Tick at))
     {running (Some started) shown (Instant.diff at started) booked (. s booked)})
    ((tuple (Some started) (Stop at))
     {running None
       shown
       Duration.zero
       booked
       (book-all (Datetime.split-days tz started at) (. s booked))})
    (_ s)))

(fn booked-on ((s : state) (d : Date.t)) : Duration.t
  (match
    (List.find?
      (lambda ((r : (tuple Date.t Duration.t))) (match r ((tuple d2 _) (Date.equal-t d d2))))
      (. s booked))
    ((Some (tuple _ len)) len)
    (None Duration.zero)))

(fn tick ((c : Eio.clock)) : action
  (Tick (Eio.Clock.now c)))

(fn elapsed ((m : Eio.mono) (start : Eio.Mono.stamp)) : Duration.t
  (Eio.Mono.since (Eio.Mono.now m) start))

(fn tick-minutes
  ((c : Eio.clock)
   (m : Eio.mono)
   (began : Instant.t)
   (start : Eio.Mono.stamp)
   (k : int)
   (left : int)
   (send : (-> action unit))
   (show : (-> Duration.t unit)))
  :
  unit
  (decreases left)
  (if (<= left 0)
    ()
    (do (Eio.Clock.sleep-until c (Instant.add began (Duration.of-minutes k)))
      (send (tick c))
      (show (elapsed m start))
      (tick-minutes c m began start (+ k 1) (- left 1) send show))))

(fn run-minutes
  ((c : Eio.clock)
   (m : Eio.mono)
   (minutes : int)
   (send : (-> action unit))
   (show : (-> Duration.t unit)))
  :
  unit
  (let ((began (Eio.Clock.now c)))
    (do (send (Start began))
      (tick-minutes c m began (Eio.Mono.now m) 1 minutes send show)
      (send (Stop (Eio.Clock.now c))))))

(val pacific : (option (Tz.t Tz.zoned))
  (Tz.of-posix? "PST8PDT,M3.2.0,M11.1.0"))

(fn wall ((tz : (Tz.t z)) (s : string)) : Instant.t
  (match (Datetime.of-local-input? tz s)
    ((Some r) (Datetime.earliest r))
    (None Instant.epoch)))

(fn day ((y : int) (m : int) (d : int)) : Date.t
  (match (Date.of-ymd? y m d)
    ((Some x) x)
    (None (Date.of-epoch-days 0))))

(test "a run across midnight books 10 min to the old date and 20 min to the new one"
  (match pacific
    ((Some tz)
     (let
       ((s
          (List.fold_left (step tz)
            idle
            [(Start (wall tz "2026-11-30T23:50"))
             (Tick (wall tz "2026-12-01T00:10"))
             (Stop (wall tz "2026-12-01T00:20"))])))
       (and (Duration.equal-t (booked-on s (day 2026 11 30)) (Duration.of-minutes 10))
         (Duration.equal-t (booked-on s (day 2026 12 1)) (Duration.of-minutes 20)))))
    (None false)))

(test "a tick shows the elapsed time and books nothing"
  (match pacific
    ((Some tz)
     (let
       ((s
          (List.fold_left (step tz)
            idle
            [(Start (wall tz "2026-11-30T23:50")) (Tick (wall tz "2026-12-01T00:10"))])))
       (and (Duration.equal-t (. s shown) (Duration.of-minutes 20))
         (= (List.length (. s booked)) 0))))
    (None false)))

(test "a second run on the same date adds to its entry"
  (match pacific
    ((Some tz)
     (let
       ((s
          (List.fold_left (step tz)
            idle
            [(Start (wall tz "2026-11-30T09:00"))
             (Stop (wall tz "2026-11-30T10:30"))
             (Start (wall tz "2026-11-30T23:50"))
             (Stop (wall tz "2026-12-01T00:20"))])))
       (and (Duration.equal-t (booked-on s (day 2026 11 30)) (Duration.of-minutes 100))
         (= (List.length (. s booked)) 2))))
    (None false)))
