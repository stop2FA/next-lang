(type gauge
  (record (level-cm : int (key "level_cm")) (read-at : Instant.t (key "read_at")))
  (derive yojson))

(module Tide
  (sig (type table)
    (type passage)
    (val table-of-yojson : (-> Yojson.Safe.t (result table (| (Json_error string)))))
    (val range-cm : (-> table (option int)))
    (val next-high : (-> table Instant.t (option Instant.t)))
    (val passage? : (-> table gauge int Instant.t (option passage)))
    (val low-water : (-> passage Instant.t))
    (val spare : (-> passage int)))
  (type stage (| (High (key "HW")) (Low (key "LW"))) (derive yojson))
  (type water
    (record (kind : stage (key "type"))
      (at : Instant.t (key "time"))
      (height-cm : int (key "height_cm")))
    (derive yojson))
  (type table
    (record (station : string (key "station_id"))
      (issued : Instant.t (key "issued_at"))
      (waters : (list water)))
    (derive yojson))
  (type passage (record (ebb-at : Instant.t) (spare-cm : int)))
  (fn range-cm ((t : table)) : (option int)
    (match (List.map (lambda ((w : water)) (. w height-cm)) (. t waters))
      ([] None)
      ((:: h rest) (Some (- (List.fold_left Int.max h rest) (List.fold_left Int.min h rest))))))
  (fn high? ((w : water)) : bool (match (. w kind) (High true) (Low false)))
  (fn first-after ((t : table) (want-high : bool) (now : Instant.t)) : (option Instant.t)
    (match
      (List.filter
        (lambda ((w : water)) (and (= (high? w) want-high) (Instant.after? (. w at) now)))
        (. t waters))
      ([] None)
      ((:: w _) (Some (. w at)))))
  (fn next-high ((t : table) (now : Instant.t)) : (option Instant.t) (first-after t true now))
  (fn passage? ((t : table) (g : gauge) (draught : int) (now : Instant.t)) : (option passage)
    (let ((spare (- (. g level-cm) draught)))
      (if (and (>= spare 50) (Instant.within? (. g read-at) now (Duration.of-minutes 20)))
        (Option.map (lambda ((e : Instant.t)) {ebb-at e spare-cm spare}) (first-after t false now))
        None)))
  (fn low-water ((p : passage)) : Instant.t (. p ebb-at))
  (fn spare ((p : passage)) : int (. p spare-cm)))

(type draught
  {v : int | (and (<= 30 v) (<= v 600))})

(fn pad ((n : int)) : string
  (if (< n 10) (^ "0" (Int.to_string n)) (Int.to_string n)))

(fn local-hhmm ((zone : (Tz.t Tz.zoned)) (i : Instant.t)) : string
  (let ((d (Datetime.in-zone zone i)))
    (^ (pad (Datetime.hour d)) (^ ":" (pad (Datetime.minute d))))))

(fn notice-at ((zone : (Tz.t Tz.zoned)) (d : Date.t) (h : int) (m : int)) : (option Instant.t)
  (Option.map Datetime.earliest (Datetime.of-civil? zone d h m 0)))

(fn advice ((zone : (Tz.t Tz.zoned)) (t : Tide.table) (g : gauge) (d : draught) (now : Instant.t)) :
  string
  (match (Tide.passage? t g d now)
    ((Some p)
     (String.concat ""
       ["cross before " (local-hhmm zone (Tide.low-water p))
         " with "
         (Int.to_string (Tide.spare p))
         " cm under the keel"]))
    (None "hold in the basin")))

(fn wait-for-flood ((c : Eio.clock) (t : Tide.table) (now : Instant.t)) : unit
  (match (Tide.next-high t now)
    ((Some h) (Eio.Clock.sleep-until c h))
    (None ())))

(fn nights-to-springs ((last : Date.t) (today : Date.t)) : int
  (match (Int.rem? (Date.days-between last today) 15)
    ((Some 0) 0)
    ((Some r) (- 15 r))
    (None 0)))

(fn json ((s : string)) : Yojson.Safe.t
  (match (Yojson.Safe.from-string s)
    ((Ok j) j)
    ((Error _) (Yojson.Safe.make Yojson.Safe.Null))))

(fn at ((s : string)) : Instant.t
  (match (Instant.parse? s)
    ((Some i) i)
    (None Instant.epoch)))

(fn day ((s : string)) : Date.t
  (match (Date.parse? s)
    ((Some d) d)
    (None (Date.of-epoch-days 0))))

(val table-json : string
  "{\"station_id\":\"pier-4\",\"issued_at\":\"2026-10-31T23:00:00-05:00\",\"waters\":[{\"type\":\"LW\",\"time\":\"2026-11-01T04:12:00Z\",\"height_cm\":40},{\"type\":\"HW\",\"time\":\"2026-11-01T10:25:00Z\",\"height_cm\":310},{\"type\":\"LW\",\"time\":\"2026-11-01T16:38:00Z\",\"height_cm\":55},{\"type\":\"HW\",\"time\":\"2026-11-01T22:51:00Z\",\"height_cm\":295}]}")

(fn reading ((level : int) (stamp : string)) : gauge
  {level-cm level read-at (at stamp)})

(test "the tidal range is the highest water less the lowest"
  (match (Tide.table-of-yojson (json table-json))
    ((Ok t) (= (Tide.range-cm t) (Some 270)))
    ((Error _) false)))

(test "nights to springs count down from the last spring tide"
  (and (= (nights-to-springs (day "2026-10-26") (day "2026-11-01")) 9)
    (= (nights-to-springs (day "2026-10-26") (day "2026-11-10")) 0)
    (= (nights-to-springs (day "2026-10-26") (day "2026-11-11")) 14)))

(test "a fresh reading with 50 cm spare permits a crossing that closes at the next low water"
  (match (tuple (Tz.of-posix? "CST6CDT,M3.2.0,M11.1.0") (Tide.table-of-yojson (json table-json)))
    ((tuple (Some zone) (Ok t))
     (= (advice zone t (reading 260 "2026-11-01T11:10:00Z") 180 (at "2026-11-01T11:25:00Z"))
       "cross before 10:38 with 80 cm under the keel"))
    (_ false)))

(test "the next high water skips one already past"
  (match (Tide.table-of-yojson (json table-json))
    ((Ok t)
     (and
       (= (Option.map Instant.to-string (Tide.next-high t (at "2026-11-01T11:00:00Z")))
         (Some "2026-11-01T22:51:00Z"))
       (Option.is_none (Tide.next-high t (at "2026-11-01T23:00:00Z")))))
    ((Error _) false)))

(test "a shallow or old reading holds the vessel; a reading a little ahead of the clock does not"
  (match (Tide.table-of-yojson (json table-json))
    ((Ok t)
     (let ((now (at "2026-11-01T11:25:00Z")))
       (and (Option.is_none (Tide.passage? t (reading 260 "2026-11-01T11:10:00Z") 230 now))
         (Option.is_none (Tide.passage? t (reading 260 "2026-11-01T10:50:00Z") 180 now))
         (match (Tide.passage? t (reading 260 "2026-11-01T11:40:00Z") 180 now)
           ((Some p) (= (Tide.spare p) 80))
           (None false)))))
    ((Error _) false)))

(test "local 01:30 on the fall-back night resolves to its first occurrence"
  (match (Tz.of-posix? "CST6CDT,M3.2.0,M11.1.0")
    ((Some zone)
     (match (notice-at zone (day "2026-11-01") 1 30)
       ((Some i)
        (and (= (Instant.to-string i) "2026-11-01T06:30:00Z")
          (= (local-hhmm zone i) "01:30")
          (= (local-hhmm zone (at "2026-11-01T07:30:00Z")) "01:30")))
       (None false)))
    (None false)))

(test "a stage tag other than HW or LW does not decode"
  (match
    (Tide.table-of-yojson
      (json
        "{\"station_id\":\"pier-4\",\"issued_at\":\"2026-10-31T23:00:00Z\",\"waters\":[{\"type\":\"slack\",\"time\":\"2026-11-01T04:12:00Z\",\"height_cm\":40}]}"))
    ((Ok _) false)
    ((Error _) true)))
