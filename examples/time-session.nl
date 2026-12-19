(type session
  (record (user : string) (until : Instant.t))
  (derive yojson eq))

(fn start-session ((now : Instant.t) (user : string)) : session
  {user user until (Instant.add now (Duration.of-hours 8))})

(fn live? ((s : session) (now : Instant.t)) : bool
  (Instant.before? now (. s until)))

(fn touch ((s : session) (now : Instant.t)) : (option session)
  (if (live? s now)
    (Some
      {user (. s user) until (Instant.max (. s until) (Instant.add now (Duration.of-minutes 30)))})
    None))

(type grant
  (record (token : string) (expires : Instant.t)))

(fn grant-of ((now : Instant.t) (token : string) (lifetime : Duration.t)) : grant
  {token token expires (Instant.add now (Duration.sub lifetime (Duration.of-minutes 1)))})

(fn current ((c : Eio.clock) (g : grant) (fetch : (-> Instant.t grant))) : grant
  (let ((now (Eio.Clock.now c))) (if (Instant.after? now (. g expires)) (fetch now) g)))

(fn bearer ((g : grant)) : string
  (^ "Bearer " (. g token)))

(type (cache a)
  (record (ttl : Duration.t) (mutable rows : (list (tuple string (tuple Eio.Mono.stamp a))))))

(fn empty-cache ((ttl : Duration.t)) : (cache a)
  {ttl ttl rows []})

(fn fresh? ((ttl : Duration.t) (age : Duration.t)) : bool
  (Duration.shorter? age ttl))

(fn lookup ((m : Eio.mono) (c : (cache a)) (k : string)) : (option a)
  (match (List.assoc? k (. c rows))
    ((Some (tuple stored v))
     (if (fresh? (. c ttl) (Eio.Mono.since (Eio.Mono.now m) stored)) (Some v) None))
    (None None)))

(fn other-key? ((k : string) (r : (tuple string (tuple Eio.Mono.stamp a)))) : bool
  (match r
    ((tuple k2 _) (not (= k k2)))))

(fn store ((m : Eio.mono) (c : (cache a)) (k : string) (v : a)) : unit
  (set! (. c rows)
    (:: (tuple k (tuple (Eio.Mono.now m) v)) (List.filter (other-key? k) (. c rows)))))

(fn cached ((m : Eio.mono) (c : (cache a)) (k : string) (compute : (-> string a))) : a
  (match (lookup m c k)
    ((Some v) v)
    (None (let ((v (compute k))) (do (store m c k v) v)))))

(fn at ((s : string)) : Instant.t
  (match (Instant.parse? s)
    ((Some i) i)
    (None Instant.epoch)))

(test "a session is live until it expires"
  (let ((s (start-session (at "2026-11-30T09:00:00Z") "ada")))
    (and (live? s (at "2026-11-30T16:59:59Z")) (not (live? s (at "2026-11-30T17:00:00Z"))))))

(test "touch slides a live session and refuses a dead one"
  (let ((s (start-session (at "2026-11-30T09:00:00Z") "ada")))
    (and (match (touch s (at "2026-11-30T16:50:00Z"))
           ((Some s2) (= (Instant.to-string (. s2 until)) "2026-11-30T17:20:00Z"))
           (None false))
      (match (touch s (at "2026-11-30T17:00:01Z"))
        ((Some _) false)
        (None true)))))

(test "the stored session carries its expiry"
  (= (Yojson.Safe.to-string (session-to-yojson (start-session (at "2026-11-30T09:00:00Z") "ada")))
    "{\"user\":\"ada\",\"until\":\"2026-11-30T17:00:00Z\"}"))

(test "a grant expires a minute before the provider's lifetime"
  (let ((g (grant-of (at "2026-11-30T09:00:00Z") "t0" (Duration.of-hours 9))))
    (and (= (Instant.to-string (. g expires)) "2026-11-30T17:59:00Z") (= (bearer g) "Bearer t0"))))

(test "an entry is fresh while younger than the ttl"
  (and (fresh? (Duration.of-seconds 30) (Duration.of-seconds 29))
    (not (fresh? (Duration.of-seconds 30) (Duration.of-seconds 30)))))
