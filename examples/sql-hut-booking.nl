(type tariff
  (| (Per-night Decimal.cents) Donation))

(type offer
  (record (hut-name : string) (tariff : tariff)))

(type offer-ask
  (record (for-hut : int (key "hut_id"))
    (first-night : Date.t (key "arrive"))
    (departure : Date.t (key "leave")))
  (derive sql-params))

(fn tariff-of ((v : Sql.value)) : (result tariff Sql.decode-error)
  (if (Sql.null? v)
    (Ok Donation)
    (match (Decimal.cents-of-sql v)
      ((Ok c) (Ok (Per-night c)))
      ((Error m) (Error (Sql.Bad-column "night_fee" m))))))

(fn offer-of-sql ((row : Sql.row)) : (result offer Sql.decode-error)
  (match (tuple (Sql.column? row "name") (Sql.column? row "night_fee"))
    ((tuple (Some n) (Some f))
     (match (Sql.to-string? n)
       ((Some name) (Result.map (lambda ((t : tariff)) {hut-name name tariff t}) (tariff-of f)))
       (None (Error (Sql.Null-column "name")))))
    ((tuple None _) (Error (Sql.Missing-column "name")))
    ((tuple _ None) (Error (Sql.Missing-column "night_fee")))))

(val offer-query : (Sql.query offer-ask offer Sql.read)
  (Sql.read-query
    "select h.name, h.night_fee from huts h join valleys v on v.id = h.valley_id where h.id = @hut_id and v.road_open and not exists (select 1 from closures c where c.hut_id = h.id and c.night >= @arrive and c.night < @leave)"
    offer-ask-to-sql
    offer-of-sql))

(fn deposit-of ((t : tariff)) : Decimal.cents
  (match t
    ((Per-night c) c)
    (Donation 0)))

(type stay-conflict
  (| (Stay-pkey (key "stays_pkey"))
    (Ref-key (key "stays_booking_ref_key"))
    (Room-nights-excl (key "stays_room_nights_excl")))
  (derive sql-conflict))

(type stay-request
  (record (room : int (key "room_id"))
    (booking-ref : string (key "booking_ref"))
    (arrive : Date.t)
    (leave : Date.t)
    (sleepers : int)
    (deposit : Decimal.cents))
  (derive sql-params))

(type stay-made
  (record (stay-id : int (key "stay_id")) (nights : int))
  (derive sql-row))

(val open-stay : (Sql.query stay-request stay-made (Sql.write stay-conflict))
  (Sql.write-query
    "insert into stays (room_id, booking_ref, nights, sleepers, deposit) values (@room_id, @booking_ref, daterange(@arrive, @leave), @sleepers, @deposit) returning stay_id, upper(nights) - lower(nights) as nights"
    stay-request-to-sql
    stay-made-of-sql
    stay-conflict-of-sql))

(type leader
  (record (email : string) (leader-name : string (key "name")) (last-room : int (key "last_room")))
  (derive sql-params))

(val remember-leader : (Sql.query leader unit (Sql.write Sql.any-conflict))
  (Sql.write-query
    "insert into leaders (email, name, last_room) values (@email, @name, @last_room) on conflict (email) do update set name = excluded.name, last_room = excluded.last_room"
    leader-to-sql
    Sql.no-rows
    Sql.any-conflict-of-sql))

(type refusal
  (| Ref-taken Room-taken (Stay-refused string) (Leader-refused string) Dropped))

(fn refused-why ((e : (Sql.write-error c))) : string
  (match e
    ((Sql.Conflict _) "a unique key")
    ((Sql.Check n) (^ "the check " n))
    ((Sql.Foreign-key n) (^ "the reference " n))
    ((Sql.Not-null n) (^ "a missing " n))
    ((Sql.Failed _) "the server")))

(fn book-step ((tx : (Sql.conn Sql.rw)) (r : stay-request) (who : leader)) :
  (result stay-made refusal)
  (borrow tx)
  (match (Sql.exec tx open-stay r)
    ((Outcome.Done [made])
     (match (Sql.exec-count tx remember-leader who)
       ((Outcome.Done _) (Ok made))
       ((Outcome.Refused e) (Error (Leader-refused (refused-why e))))
       ((Outcome.Unknown _) (Error Dropped))))
    ((Outcome.Done _) (Error (Stay-refused "the insert returned no single row")))
    ((Outcome.Refused (Sql.Conflict Ref-key)) (Error Ref-taken))
    ((Outcome.Refused (Sql.Conflict Room-nights-excl)) (Error Room-taken))
    ((Outcome.Refused e) (Error (Stay-refused (refused-why e))))
    ((Outcome.Unknown _) (Error Dropped))))

(type booking
  (| (Booked stay-made)
    (Already-booked string)
    (Room-full Date.t)
    (Turned-away string)
    (Unconfirmed string)))

(fn refusal-text ((e : refusal)) : string
  (match e
    (Ref-taken "booking reference taken")
    (Room-taken "room taken on those nights")
    ((Stay-refused m) (^ "stay refused by " m))
    ((Leader-refused m) (^ "leader refused by " m))
    (Dropped "the connection dropped mid-transaction")))

(fn verdict ((o : (Outcome.t stay-made (Sql.tx-error refusal))) (r : stay-request)) : booking
  (match o
    ((Outcome.Done m) (Booked m))
    ((Outcome.Refused (Sql.Rolled-back Ref-taken)) (Already-booked (. r booking-ref)))
    ((Outcome.Refused (Sql.Rolled-back Room-taken)) (Room-full (. r arrive)))
    ((Outcome.Refused (Sql.Rolled-back e)) (Turned-away (refusal-text e)))
    ((Outcome.Refused (Sql.Tx-failed _)) (Turned-away "the transaction did not start"))
    ((Outcome.Unknown _) (Unconfirmed (. r booking-ref)))))

(fn in-one-tx ((c : (Sql.conn Sql.rw)) (r : stay-request) (who : leader)) :
  (result (Outcome.t stay-made (Sql.tx-error refusal)) unit)
  (let ((o
          (Sql.transaction c
            (lambda ((tx : (Sql.conn Sql.rw))) (let ((out (book-step tx r who)) (_ tx)) out))))
        (_ c))
    (Ok o)))

(fn book ((p : (Sql.pool Sql.rw)) (r : stay-request) (who : leader) (tries : {n : int | (>= n 0)}))
  :
  booking
  (decreases tries)
  (match (Sql.with-conn p (lambda ((c : (Sql.conn Sql.rw))) (in-one-tx c r who)))
    ((Ok (Outcome.Unknown e))
     (if (> tries 0) (book p r who (- tries 1)) (verdict (Outcome.Unknown e) r)))
    ((Ok o) (verdict o r))
    ((Error (Sql.Pool-error _)) (Turned-away "no connection"))
    ((Error (Sql.Returned _)) (Turned-away "no connection"))))

(fn booking-ref-of ((request-id : string)) : string
  (Idem.to-text (Idem.of-parts ["hut-stay" request-id])))

(fn booking-text ((b : booking)) : string
  (match b
    ((Booked m)
     (^ "booked stay "
       (^ (Int.to_string (. m stay-id)) (^ " for " (^ (Int.to_string (. m nights)) " nights")))))
    ((Already-booked ref) (^ "already booked under " ref))
    ((Room-full d) (^ "room full from " (Date.to-string d)))
    ((Turned-away m) (^ "turned away: " m))
    ((Unconfirmed ref) (^ "unconfirmed; look up " ref))))

(val texts : (list string)
  [(Sql.text-of offer-query)
   (String.concat "," (Sql.param-names offer-query))
   (Sql.text-of open-stay)
   (String.concat "," (Sql.param-names open-stay))
   (Sql.text-of remember-leader)
   (String.concat "," (Sql.param-names remember-leader))])

(val deployments : Deploy.table
  (Deploy.table ~dev:
    (Deploy.dev-settings ~host:
      "localhost"
      ~port:
      5432
      ~database:
      "hutbook_dev"
      ~user:
      "hutbook"
      ~password_env:
      "HUTBOOK_DB_PASSWORD_DEV")
    ~test:
    (Deploy.test-settings ~host:
      "localhost"
      ~port:
      5432
      ~database:
      "hutbook_test"
      ~user:
      "hutbook"
      ~password_env:
      "HUTBOOK_DB_PASSWORD_TEST")
    ~staging:
    Deploy.no-staging
    ~prod:
    (Deploy.prod-settings ~host:
      "db.example.invalid"
      ~port:
      5432
      ~database:
      "hutbook"
      ~user:
      "hutbook"
      ~password_env:
      "HUTBOOK_DB_PASSWORD_PROD")))

(fn error-line ((e : Deploy.error)) : string
  (Format.to-string Deploy.pp-error e))

(fn day ((s : string)) : Date.t
  (match (Date.parse? s)
    ((Some d) d)
    (None (Date.of-epoch-days 0))))

(fn ask-offer ((c : (Sql.conn Sql.rw)) (ask : offer-ask)) : (result (list offer) Sql.error)
  (let ((r (Sql.fetch c offer-query ask))
        (_ c))
    r))

(fn weekend ((p : (Sql.pool Sql.rw))) : string
  (let ((ask {for-hut 3 first-night (day "2026-07-17") departure (day "2026-07-19")}))
    (match (Sql.with-conn p (lambda ((c : (Sql.conn Sql.rw))) (ask-offer c ask)))
      ((Ok [o])
       (booking-text
         (book p
           {room 31
             booking-ref
             (booking-ref-of "web-request-77")
             arrive
             (. ask first-night)
             leave
             (. ask departure)
             sleepers
             4
             deposit
             (deposit-of (. o tariff))}
           {email "leader@example.invalid" leader-name "R. Fell" last-room 31}
           1)))
      ((Ok _) "the hut is closed or unknown on those nights")
      ((Error _) "the offer lookup failed"))))

(fn run-db ((env : Eio.env) (cfg : Sql.config)) : (list string)
  (match (Sql.pool (Eio.Stdenv.net env) cfg 2)
    ((Ok p) (let ((line (weekend p))) (do (Sql.close-pool p) [line])))
    ((Error _) ["connect: failed"])))

(fn on-settings ((env : Eio.env) (s : (Deploy.settings e))) : (list string)
  (match (Sql.config-of env s)
    ((Ok cfg) (run-db env cfg))
    ((Error e) [(error-line e)])))

(fn main ((env : Eio.env)) : unit
  (let
    ((lines (match (Deploy.select env deployments)
              ((Ok (Deploy.Dev s)) (on-settings env s))
              ((Ok (Deploy.Test s)) (on-settings env s))
              ((Ok (Deploy.Staging s)) (on-settings env s))
              ((Ok (Deploy.Prod s)) (on-settings env s))
              ((Error Deploy.Unset) texts)
              ((Error e) [(error-line e)]))))
    (Eio.Flow.copy_string (String.concat "\n" (List.append lines [""])) (Eio.Stdenv.stdout env))))

(fn wire ((ps : (list (tuple string Sql.value)))) : (list (tuple string (option string)))
  (List.map
    (lambda ((p : (tuple string Sql.value))) (let (((tuple k v) p)) (tuple k (Sql.to-string? v))))
    ps))

(fn offer-row ((fee : (option string))) : Sql.row
  (Sql.row-of-list [(tuple "name" (Some "Scree Hut")) (tuple "night_fee" fee)]))

(val request : stay-request
  {room 31
    booking-ref
    "ref"
    arrive
    (day "2026-07-17")
    leave
    (day "2026-07-19")
    sleepers
    4
    deposit
    1250})

(test "a NULL night fee is a donation-only hut, and its deposit is zero"
  (match (offer-of-sql (offer-row None))
    ((Ok o) (and (= (. o hut-name) "Scree Hut") (= (deposit-of (. o tariff)) 0)))
    ((Error _) false)))

(test "the offer binds hut and nights in text order and joins its valley"
  (and (= (Sql.param-names offer-query) ["hut_id" "arrive" "leave"])
    (= (Sql.text-of offer-query)
      "select h.name, h.night_fee from huts h join valleys v on v.id = h.valley_id where h.id = $1 and v.road_open and not exists (select 1 from closures c where c.hut_id = h.id and c.night >= $2 and c.night < $3)")))

(test "a request id gives one booking reference, a second request another"
  (and (= (booking-ref-of "r-1") (booking-ref-of "r-1"))
    (not (= (booking-ref-of "r-1") (booking-ref-of "r-2")))))

(test "a fee decodes to cents; three fraction digits are a Bad-column, a missing column no donation"
  (and (match (offer-of-sql (offer-row (Some "18.40")))
         ((Ok o) (= (deposit-of (. o tariff)) 1840))
         ((Error _) false))
    (match (offer-of-sql (offer-row (Some "18.405")))
      ((Error (Sql.Bad-column "night_fee" _)) true)
      (_ false))
    (match (offer-of-sql (Sql.row-of-list [(tuple "name" (Some "Scree Hut"))]))
      ((Error (Sql.Missing-column "night_fee")) true)
      (_ false))))

(test "an overlap rolls back as a full room; a duplicate reference is the stay already booked"
  (and
    (= (booking-text (verdict (Outcome.Refused (Sql.Rolled-back Room-taken)) request))
      "room full from 2026-07-17")
    (= (booking-text (verdict (Outcome.Refused (Sql.Rolled-back Ref-taken)) request))
      "already booked under ref")
    (=
      (booking-text
        (verdict (Outcome.Refused (Sql.Rolled-back (Leader-refused "the server"))) request))
      "turned away: leader refused by the server")))

(test "the stay insert binds a date range and reads back the night count"
  (and
    (= (Sql.text-of open-stay)
      "insert into stays (room_id, booking_ref, nights, sleepers, deposit) values ($1, $2, daterange($3, $4), $5, $6) returning stay_id, upper(nights) - lower(nights) as nights")
    (= (wire (stay-request-to-sql request))
      [(tuple "room_id" (Some "31"))
       (tuple "booking_ref" (Some "ref"))
       (tuple "arrive" (Some "2026-07-17"))
       (tuple "leave" (Some "2026-07-19"))
       (tuple "sleepers" (Some "4"))
       (tuple "deposit" (Some "12.50"))])))

(test "a lost commit is unconfirmed under its reference; a made stay prints its nights"
  (and
    (= (booking-text (verdict (Outcome.Unknown (Sql.Tx-failed (Sql.Connection "reset"))) request))
      "unconfirmed; look up ref")
    (= (booking-text (verdict (Outcome.Done {stay-id 8 nights 2}) request))
      "booked stay 8 for 2 nights")))

(test "the three constraint names decode; another name is None"
  (and (match (stay-conflict-of-sql "stays_room_nights_excl")
         ((Some Room-nights-excl) true)
         (_ false))
    (match (stay-conflict-of-sql "stays_booking_ref_key")
      ((Some Ref-key) true)
      (_ false))
    (match (stay-conflict-of-sql "stays_pkey")
      ((Some Stay-pkey) true)
      (_ false))
    (match (stay-conflict-of-sql "stays_sleepers_check")
      (None true)
      (_ false))))

(test "the leader upsert is a write with no rows, over its own conflict target"
  (and (= (Sql.param-names remember-leader) ["email" "name" "last_room"])
    (= (Sql.text-of remember-leader)
      "insert into leaders (email, name, last_room) values ($1, $2, $3) on conflict (email) do update set name = excluded.name, last_room = excluded.last_room")))
