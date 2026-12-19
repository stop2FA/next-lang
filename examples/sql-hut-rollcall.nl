(import Sys (ocaml "nli/sys.nli"))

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

(type roll-ask
  (record (warden : Rota.on-duty (key "rota.warden")) (hut : int (key "hut_id")) (night : Date.t))
  (derive sql-params))

(type roll-line
  (record (party : string (key "booking_ref"))
    (heads : int (key "sleepers"))
    (arrived : bool (key "checked_in")))
  (derive sql-row))

(val roll-query : (Sql.query roll-ask roll-line Sql.read)
  (Sql.read-query
    "select s.booking_ref, s.sleepers, s.checked_in from stays s join rooms r on r.id = s.room_id join rota w on w.hut_id = r.hut_id and w.night = @night where w.warden_id = @rota.warden and r.hut_id = @hut_id and lower(s.nights) <= @night and upper(s.nights) > @night order by s.booking_ref"
    roll-ask-to-sql
    roll-line-of-sql))

(type route
  (| Notices (Hut-page string) (Roll-call int Date.t) (Rota-week int)))

(type answer
  (| (Text string) (Roll roll-ask) Not-on-duty))

(fn answer-of ((b : Rota.badge) (r : route)) : answer
  (match r
    (Notices (Text "notices"))
    ((Hut-page slug) (Text (^ "hut " slug)))
    ((Roll-call hut night)
     (match (Rota.on-duty? b hut)
       ((Some d) (Roll {warden d hut hut night night}))
       (None Not-on-duty)))
    ((Rota-week hut)
     (if (= (Rota.badge-hut b) hut) (Text (^ "rota of hut " (Int.to_string hut))) Not-on-duty))))

(fn hut-route ((n : int) (rest : (list string))) : (option route)
  (match rest
    ([] (Some (Rota-week n)))
    (["roll" d] (Option.map (lambda ((night : Date.t)) (Roll-call n night)) (Date.parse? d)))
    (_ None)))

(fn route-of ((path : (list string))) : (option route)
  (match path
    (["notices"] (Some Notices))
    (["hut" id] (match (Int.of_string? id) ((Some _) None) (None (Some (Hut-page id)))))
    ((:: "rota" (:: id rest)) (match (Int.of_string? id) ((Some n) (hut-route n rest)) (None None)))
    (_ None)))

(fn line-text ((l : roll-line)) : string
  (^ (. l party) (^ " x" (^ (Int.to_string (. l heads)) (if (. l arrived) " in" " expected")))))

(val texts : (list string)
  [(Sql.text-of roll-query) (String.concat "," (Sql.param-names roll-query))])

(val deployments : Deploy.table
  (Deploy.table ~dev:
    (Deploy.dev-settings ~host:
      "localhost"
      ~port:
      5432
      ~database:
      "hutbook_dev"
      ~user:
      "rollcall"
      ~password_env:
      "ROLLCALL_DB_PASSWORD_DEV")
    ~test:
    (Deploy.test-settings ~host:
      "localhost"
      ~port:
      5432
      ~database:
      "hutbook_test"
      ~user:
      "rollcall"
      ~password_env:
      "ROLLCALL_DB_PASSWORD_TEST")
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
      "rollcall"
      ~password_env:
      "ROLLCALL_DB_PASSWORD_PROD")))

(fn error-line ((e : Deploy.error)) : string
  (Format.to-string Deploy.pp-error e))

(fn read-roll ((env : Eio.env) (cfg : Sql.config) (q : roll-ask)) : (list string)
  (match (Sql.connect-read-only (Eio.Stdenv.net env) cfg)
    ((Ok c)
     (let ((rows (Sql.fetch c roll-query q)))
       (do (Sql.close c)
         (match rows
           ((Ok []) ["nobody booked tonight"])
           ((Ok ls) (List.map line-text ls))
           ((Error _) ["roll call: query failed"])))))
    ((Error _) ["connect: failed"])))

(fn respond ((env : Eio.env) (cfg : Sql.config) (b : Rota.badge) (path : (list string))) :
  (list string)
  (match (Option.map (answer-of b) (route-of path))
    ((Some (Text t)) [t])
    ((Some (Roll q)) (read-roll env cfg q))
    ((Some Not-on-duty) ["403 not on duty at this hut"])
    (None ["404 no such page"])))

(fn with-badge ((env : Eio.env) (cfg : Sql.config)) : (list string)
  (match (Array.to_list Sys.argv)
    ([_ token night]
     (match (Secret.of-env? "ROLLCALL_BADGE_KEY")
       ((Some key)
        (match (Rota.badge-of? key token)
          ((Some b) (respond env cfg b ["rota" (Int.to_string (Rota.badge-hut b)) "roll" night]))
          (None ["401: the badge does not verify"])))
       (None ["ROLLCALL_BADGE_KEY is unset"])))
    (_ ["usage: sql-hut-rollcall BADGE YYYY-MM-DD"])))

(fn on-settings ((env : Eio.env) (s : (Deploy.settings e))) : (list string)
  (match (Sql.config-of env s)
    ((Ok cfg) (with-badge env cfg))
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

(fn answer-for ((token : string) (path : (list string))) : (option answer)
  (lint-allow secret-literal "the tests' own badge key, never a deployed one")
  (match (tuple (Rota.badge-of? (Secret.of-string "hut-key") token) (route-of path))
    ((tuple (Some b) (Some r)) (Some (answer-of b r)))
    (_ None)))

(test "notices and a hut page are open to any verified badge"
  (and (match (answer-for "12:4:hut-key" ["notices"])
         ((Some (Text "notices")) true)
         (_ false))
    (match (answer-for "12:4:hut-key" ["hut" "scree"])
      ((Some (Text "hut scree")) true)
      (_ false))))

(test "paths parse into routes; a numeric slug, a bad date or a bad hut is no route"
  (and (match (route-of ["rota" "3" "roll" "2026-07-17"])
         ((Some (Roll-call 3 _)) true)
         (_ false))
    (match (route-of ["hut" "scree"])
      ((Some (Hut-page "scree")) true)
      (_ false))
    (match (route-of ["hut" "3"])
      (None true)
      (_ false))
    (match (route-of ["rota" "3" "roll" "2026-02-30"])
      (None true)
      (_ false))
    (match (route-of ["rota" "three"])
      (None true)
      (_ false))))

(test "a warden on duty at hut 3 gets the roll call, sent as the warden's own id"
  (match (answer-for "12:3:hut-key" ["rota" "3" "roll" "2026-07-17"])
    ((Some (Roll q))
     (=
       (List.map
         (lambda ((p : (tuple string Sql.value)))
           (let (((tuple k v) p)) (^ k (^ "=" (Option.value (Sql.to-string? v) "NULL")))))
         (roll-ask-to-sql q))
       ["rota.warden=12" "hut_id=3" "night=2026-07-17"]))
    (_ false)))

(test "a badge for another hut is not on duty here; its own rota page is open to it"
  (and (match (answer-for "12:4:hut-key" ["rota" "3" "roll" "2026-07-17"])
         ((Some Not-on-duty) true)
         (_ false))
    (match (answer-for "12:4:hut-key" ["rota" "3"])
      ((Some Not-on-duty) true)
      (_ false))
    (match (answer-for "12:4:hut-key" ["rota" "4"])
      ((Some (Text "rota of hut 4")) true)
      (_ false))))

(test "a badge under another key, or of the wrong shape, verifies as nobody"
  (and (match (answer-for "12:3:stolen" ["notices"])
         (None true)
         (_ false))
    (match (answer-for "12:3" ["notices"])
      (None true)
      (_ false))
    (match (answer-for "w12:3:hut-key" ["notices"])
      (None true)
      (_ false))))

(test "the roll call binds the night once for both of its uses, the warden second"
  (and (= (Sql.param-names roll-query) ["night" "rota.warden" "hut_id"])
    (= (Sql.text-of roll-query)
      "select s.booking_ref, s.sleepers, s.checked_in from stays s join rooms r on r.id = s.room_id join rota w on w.hut_id = r.hut_id and w.night = $1 where w.warden_id = $2 and r.hut_id = $3 and lower(s.nights) <= $1 and upper(s.nights) > $1 order by s.booking_ref")))

(test "a roll line decodes the arrival flag; a NULL sleeper count is an error"
  (and (match
         (roll-line-of-sql
           (Sql.row-of-list
             [(tuple "booking_ref" (Some "b-1"))
              (tuple "sleepers" (Some "4"))
              (tuple "checked_in" (Some "f"))]))
         ((Ok l) (= (line-text l) "b-1 x4 expected"))
         ((Error _) false))
    (match
      (roll-line-of-sql
        (Sql.row-of-list
          [(tuple "booking_ref" (Some "b-2"))
           (tuple "sleepers" None)
           (tuple "checked_in" (Some "t"))]))
      ((Error (Sql.Null-column "sleepers")) true)
      (_ false))))
