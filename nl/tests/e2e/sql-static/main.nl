(type page-size {v : int | (and (< 0 v) (<= v 100))})
(type search-in (record (needle : Req.text) (limit : page-size)))

(fn search-in-to-sql ((x : search-in)) : (list (tuple string Sql.value))
  [(tuple "needle" (Sql.of-string (^ "%" (^ (Sql.escape-like-req (. x needle)) "%"))))
   (tuple "limit" (Sql.of-int (. x limit)))])

(type tool-row (record (id : int) (code : string) (label : (option string)) (serviced_on : (option Date.t))) (derive sql-row))

(val search-query : (Sql.query search-in tool-row Sql.read)
  (Sql.read-query
    "select t.id, t.code, t.label, t.serviced_on from tools t where t.label ilike @needle escape '\\' and t.retired_on is null order by t.code limit @limit"
    search-in-to-sql tool-row-of-sql))

(type by-id (record (tool-id : int (key "id"))) (derive sql-params))

(val tool-query : (Sql.query by-id tool-row Sql.read)
  (Sql.read-query "select t.id, t.code, t.label, t.serviced_on from tools t join shelves s on s.id = t.shelf_id where t.id = @id and s.open" by-id-to-sql tool-row-of-sql))

(type due-row (record (tag-code : string (key "code")) (last-service : (option Date.t) (key "serviced_on"))) (derive sql-row))

(val due-query : (Sql.query unit due-row Sql.read)
  (Sql.read-query "select code, serviced_on from tools where retired_on is null order by serviced_on nulls first, code" Sql.no-params due-row-of-sql))

(type shelf-row (record (shelf : string (key "name")) (n : int)) (derive sql-row))

(val shelves-query : (Sql.query unit shelf-row Sql.read)
  (Sql.read-query
    "select s.name, count(t.id)::int4 as n from shelves s left join tools t on t.shelf_id = s.id group by s.name order by n desc, s.name"
    Sql.no-params shelf-row-of-sql))

(type tariff (| (Per-night Decimal.cents) Donation))

(type offer (record (hut-name : string) (tariff : tariff)))

(type offer-ask (record (for-hut : int (key "hut_id")) (first-night : Date.t (key "arrive")) (departure : Date.t (key "leave"))) (derive sql-params))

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
    offer-ask-to-sql offer-of-sql))

(type stay-conflict
  (| (Stay-pkey (key "stays_pkey")) (Ref-key (key "stays_booking_ref_key")) (Room-nights-excl (key "stays_room_nights_excl")))
  (derive sql-conflict))

(type stay-request
  (record (room : int (key "room_id")) (booking-ref : string (key "booking_ref")) (arrive : Date.t) (leave : Date.t) (sleepers : int) (deposit : Decimal.cents))
  (derive sql-params))

(type stay-made (record (stay-id : int (key "stay_id")) (nights : int)) (derive sql-row))

(val open-stay : (Sql.query stay-request stay-made (Sql.write stay-conflict))
  (Sql.write-query
    "insert into stays (room_id, booking_ref, nights, sleepers, deposit) values (@room_id, @booking_ref, daterange(@arrive, @leave), @sleepers, @deposit) returning stay_id, upper(nights) - lower(nights) as nights"
    stay-request-to-sql stay-made-of-sql stay-conflict-of-sql))

(type leader (record (email : string) (leader-name : string (key "name")) (last-room : int (key "last_room"))) (derive sql-params))

(val remember-leader : (Sql.query leader unit (Sql.write Sql.any-conflict))
  (Sql.write-query
    "insert into leaders (email, name, last_room) values (@email, @name, @last_room) on conflict (email) do update set name = excluded.name, last_room = excluded.last_room"
    leader-to-sql Sql.no-rows Sql.any-conflict-of-sql))

(module Rota
  (sig (type badge)
    (type on-duty)
    (val badge-of? : (-> Secret.t string (option badge)))
    (val badge-hut : (-> badge int))
    (val on-duty? : (-> badge int (option on-duty)))
    (val on-duty-to-sql : (-> on-duty Sql.value)))
  (type badge (record (warden-id : int) (hut-id : int)))
  (type on-duty (record (duty-warden : int)))
  (fn badge-of? ((key : Secret.t) (token : string)) : (option badge)
    (match (String.split_on_char ':' token)
      ([w h tag]
       (match (tuple (Int.of_string? w) (Int.of_string? h))
         ((tuple (Some wid) (Some hid))
          (if (Secret.equal? (Secret.of-string tag) key) (Some {warden-id wid hut-id hid}) None))
         (_ None)))
      (_ None)))
  (fn badge-hut ((b : badge)) : int (. b hut-id))
  (fn on-duty? ((b : badge) (hut : int)) : (option on-duty)
    (if (= (. b hut-id) hut) (Some {duty-warden (. b warden-id)}) None))
  (fn on-duty-to-sql ((d : on-duty)) : Sql.value (Sql.of-int (. d duty-warden))))

(type roll-ask (record (warden : Rota.on-duty (key "rota.warden")) (hut : int (key "hut_id")) (night : Date.t)) (derive sql-params))

(type roll-line (record (party : string (key "booking_ref")) (heads : int (key "sleepers")) (arrived : bool (key "checked_in"))) (derive sql-row))

(val roll-query : (Sql.query roll-ask roll-line Sql.read)
  (Sql.read-query
    "select s.booking_ref, s.sleepers, s.checked_in from stays s join rooms r on r.id = s.room_id join rota w on w.hut_id = r.hut_id and w.night = @night where w.warden_id = @rota.warden and r.hut_id = @hut_id and lower(s.nights) <= @night and upper(s.nights) > @night order by s.booking_ref"
    roll-ask-to-sql roll-line-of-sql))

(fn query-lines ((name : string) (text : string) (names : (list string))) : (list string)
  [(^ name (^ ": " text)) (^ name (^ " params: " (match names ([] "(none)") (_ (String.concat "," names)))))])

(fn wire-lines ((name : string) (ps : (list (tuple string Sql.value)))) : (list string)
  (List.map
    (lambda ((p : (tuple string Sql.value)))
      (let (((tuple k v) p))
        (^ name (^ " " (^ k (^ "=" (match (Sql.to-string? v) ((Some s) s) (None "NULL"))))))))
    ps))

(fn decode-error-text ((e : Sql.decode-error)) : string
  (match e
    ((Sql.Missing-column k) (^ "Missing-column " k))
    ((Sql.Null-column k) (^ "Null-column " k))
    ((Sql.Bad-column k m) (^ "Bad-column " (^ k (^ " " m))))))

(fn decoded ((name : string) (r : (result string Sql.decode-error))) : string
  (^ name (^ " " (match r ((Ok s) (^ "Ok " s)) ((Error e) (^ "Error " (decode-error-text e)))))))

(fn opt ((s : (option string))) : string (match s ((Some x) x) (None "None")))

(fn tool-text ((r : (result tool-row Sql.decode-error))) : (result string Sql.decode-error)
  (match r
    ((Ok t) (Ok (^ (Int.to_string (. t id)) (^ " " (^ (. t code) (^ " " (^ (opt (. t label)) (^ " " (opt (Option.map Date.to-string (. t serviced_on)))))))))))
    ((Error e) (Error e))))

(fn due-text ((r : (result due-row Sql.decode-error))) : (result string Sql.decode-error)
  (match r ((Ok d) (Ok (^ (. d tag-code) (^ " " (opt (Option.map Date.to-string (. d last-service))))))) ((Error e) (Error e))))

(fn shelf-text ((r : (result shelf-row Sql.decode-error))) : (result string Sql.decode-error)
  (match r ((Ok s) (Ok (^ (. s shelf) (^ " " (Int.to_string (. s n)))))) ((Error e) (Error e))))

(fn offer-text ((r : (result offer Sql.decode-error))) : (result string Sql.decode-error)
  (match r
    ((Ok o) (Ok (^ (. o hut-name) (match (. o tariff) ((Per-night c) (^ " Per-night " (Decimal.to-string-cents c))) (Donation " Donation")))))
    ((Error e) (Error e))))

(fn stay-text ((r : (result stay-made Sql.decode-error))) : (result string Sql.decode-error)
  (match r ((Ok s) (Ok (^ (Int.to_string (. s stay-id)) (^ " nights " (Int.to_string (. s nights)))))) ((Error e) (Error e))))

(fn roll-text ((r : (result roll-line Sql.decode-error))) : (result string Sql.decode-error)
  (match r
    ((Ok l) (Ok (^ (. l party) (^ " " (^ (Int.to_string (. l heads)) (if (. l arrived) " in" " expected"))))))
    ((Error e) (Error e))))

(fn conflict-line ((name : string)) : string
  (^ "conflict " (^ name (^ " " (match (stay-conflict-of-sql name) ((Some Stay-pkey) "Stay-pkey") ((Some Ref-key) "Ref-key") ((Some Room-nights-excl) "Room-nights-excl") (None "None"))))))

(fn rl ((cols : (list (tuple string (option string))))) : Sql.row (Sql.row-of-list cols))

(fn day ((s : string)) : Date.t (match (Date.parse? s) ((Some d) d) (None (Date.of-epoch-days 0))))

(fn offer-row ((name : (option string)) (fee : (option string))) : Sql.row (rl [(tuple "name" name) (tuple "night_fee" fee)]))

(val roll-params : (list string)
  (lint-allow secret-literal "the e2e case's own key, never a deployed one")
  (match (Option.bind (Rota.badge-of? (Secret.of-string "hut-key") "12:3:hut-key") (lambda ((b : Rota.badge)) (Rota.on-duty? b 3)))
    ((Some d) (wire-lines "rollcall roll-ask" (roll-ask-to-sql {warden d hut 3 night (day "2026-07-17")})))
    (None ["rollcall roll-ask: not on duty"])))

(val lines : (list string)
  (List.concat
    [(query-lines "tools search" (Sql.text-of search-query) (Sql.param-names search-query))
     (query-lines "tools by-id" (Sql.text-of tool-query) (Sql.param-names tool-query))
     (query-lines "tools due" (Sql.text-of due-query) (Sql.param-names due-query))
     (query-lines "tools shelves" (Sql.text-of shelves-query) (Sql.param-names shelves-query))
     (query-lines "rollcall roll" (Sql.text-of roll-query) (Sql.param-names roll-query))
     (query-lines "booking offer" (Sql.text-of offer-query) (Sql.param-names offer-query))
     (query-lines "booking open-stay" (Sql.text-of open-stay) (Sql.param-names open-stay))
     (query-lines "booking leader" (Sql.text-of remember-leader) (Sql.param-names remember-leader))
     (wire-lines "tools search-in" (search-in-to-sql {needle (Req.of-string "3/4%_in\\") limit 20}))
     roll-params
     (wire-lines "booking offer-ask" (offer-ask-to-sql {for-hut 3 first-night (day "2026-07-17") departure (day "2026-07-19")}))
     (wire-lines "booking stay-request"
       (stay-request-to-sql {room 31 booking-ref "HB-0042" arrive (day "2026-07-17") leave (day "2026-07-19") sleepers 4 deposit 1840}))
     (wire-lines "booking leader" (leader-to-sql {email "leader@example.invalid" leader-name "R. Fell" last-room 31}))
     [(decoded "decode tool-row"
        (tool-text (tool-row-of-sql (rl [(tuple "id" (Some "7")) (tuple "code" (Some "DR-07")) (tuple "label" None) (tuple "serviced_on" (Some "2026-11-09"))]))))
      (decoded "decode due-row" (due-text (due-row-of-sql (rl [(tuple "code" (Some "SW-02")) (tuple "serviced_on" None)]))))
      (decoded "decode due-row" (due-text (due-row-of-sql (rl [(tuple "code" None) (tuple "serviced_on" (Some "2026-11-09"))]))))
      (decoded "decode shelf-row" (shelf-text (shelf-row-of-sql (rl [(tuple "name" (Some "bench"))]))))
      (decoded "decode shelf-row" (shelf-text (shelf-row-of-sql (rl [(tuple "name" (Some "bench")) (tuple "n" (Some "many"))]))))
      (decoded "decode offer" (offer-text (offer-of-sql (offer-row (Some "Scree Hut") None))))
      (decoded "decode offer" (offer-text (offer-of-sql (offer-row (Some "Scree Hut") (Some "18.40")))))
      (decoded "decode offer" (offer-text (offer-of-sql (offer-row (Some "Scree Hut") (Some "18.405")))))
      (decoded "decode offer" (offer-text (offer-of-sql (offer-row None (Some "18.40")))))
      (decoded "decode offer" (offer-text (offer-of-sql (rl [(tuple "night_fee" (Some "18.40"))]))))
      (decoded "decode stay-made" (stay-text (stay-made-of-sql (rl [(tuple "stay_id" (Some "88")) (tuple "nights" (Some "2"))]))))
      (decoded "decode stay-made" (stay-text (stay-made-of-sql (rl [(tuple "stay_id" (Some "88")) (tuple "nights" (Some "two"))]))))
      (decoded "decode roll-line"
        (roll-text (roll-line-of-sql (rl [(tuple "booking_ref" (Some "HB-0042")) (tuple "sleepers" (Some "4")) (tuple "checked_in" (Some "t"))]))))
      (decoded "decode roll-line"
        (roll-text (roll-line-of-sql (rl [(tuple "booking_ref" (Some "HB-0042")) (tuple "sleepers" (Some "4")) (tuple "checked_in" (Some "maybe"))]))))
      (^ "escape-like " (Sql.escape-like "50%_off\\"))
      (conflict-line "stays_room_nights_excl")
      (conflict-line "stays_booking_ref_key")
      (conflict-line "stays_sleepers_check")]]))

(fn main ((env : Eio.env)) : unit
  (Eio.Flow.copy_string (String.concat "\n" (List.append lines [""])) (Eio.Stdenv.stdout env)))
