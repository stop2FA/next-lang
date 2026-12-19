(import Sys (ocaml "nli/sys.nli"))

(type room-ask
  (record (at-hut : int (key "hut_id")))
  (derive sql-params))

(type room
  (record (room-id : int (key "room_id")) (label : string) (free : int))
  (derive sql-row))

(val rooms-query : (Mssql.query room-ask room Sql.read)
  (Mssql.read-query
    "select [r].[room_id], [r].[label], [r].[bunks] - [r].[taken] as free from [rooms] r where [r].[hut_id] = @hut_id and [r].[label] not like N'Warden''s%' order by free desc"
    room-ask-to-sql
    room-ask-sql-types
    room-of-sql))

(type arrival-conflict
  (| (Pk-arrivals (key "PK_arrivals"))
    (Uq-arrivals-stay-ref (key "UQ_arrivals_stay_ref"))
    (Ix-arrivals-lantern (key "IX_arrivals_lantern_tag")))
  (derive sql-conflict))

(type check-in
  (record (stay-ref : string (key "stay_ref"))
    (heads : int)
    (cash : Decimal.cents (key "cash_paid"))
    (dog : bool (key "with_dog")))
  (derive sql-params))

(type arrival
  (record (arrival-id : int (key "arrival_id")) (lantern : int (key "lantern_tag")))
  (derive sql-row))

(val record-arrival : (Mssql.query check-in arrival (Sql.write arrival-conflict))
  (Mssql.write-query
    "insert into arrivals (stay_ref, heads, cash_paid, with_dog) output inserted.arrival_id, inserted.lantern_tag values (@stay_ref, @heads, @cash_paid, @with_dog)"
    check-in-to-sql
    check-in-sql-types
    arrival-of-sql
    arrival-conflict-of-sql))

(type bunk-take
  (record (into-room : int (key "room_id")) (party-size : int (key "heads")))
  (derive sql-params))

(val take-bunks : (Mssql.query bunk-take unit (Sql.write Sql.any-conflict))
  (Mssql.write-query
    "update rooms set taken = taken + @heads where room_id = @room_id and bunks - taken >= @heads"
    bunk-take-to-sql
    bunk-take-sql-types
    Sql.no-rows
    Sql.any-conflict-of-sql))

(type sweep
  (record (sweep-hut : int (key "hut_id")) (today : Date.t))
  (derive sql-params))

(type swept
  (record (released : int) (remaining : int))
  (derive sql-row))

(val sweep-holds : (Mssql.query sweep swept (Sql.write Sql.any-conflict))
  (Mssql.batch-query
    "declare @cutoff date = dateadd(day, -2, @today);\ndelete from holds where hut_id = @hut_id and placed_on < @cutoff and settled = 0;\ndeclare @released int = @@rowcount;\nselect @released as released, (select count(*) from holds where hut_id = @hut_id) as remaining"
    sweep-to-sql
    sweep-sql-types
    swept-of-sql
    Sql.any-conflict-of-sql))

(type desk-error
  (| Already-arrived Room-full (Desk-refused string) Line-dropped))

(fn why ((e : (Sql.write-error c))) : string
  (match e
    ((Sql.Conflict _) "a unique key")
    ((Sql.Check n) (^ "the check " n))
    ((Sql.Foreign-key n) (^ "the reference " n))
    ((Sql.Not-null n) (^ "a missing " n))
    ((Sql.Failed _) "the server")))

(fn bunk-step ((tx : (Mssql.conn Sql.rw)) (a : arrival) (b : bunk-take)) :
  (result arrival desk-error)
  (borrow tx)
  (match (Mssql.exec-count tx take-bunks b)
    ((Outcome.Done 1) (Ok a))
    ((Outcome.Done _) (Error Room-full))
    ((Outcome.Refused e) (Error (Desk-refused (why e))))
    ((Outcome.Unknown _) (Error Line-dropped))))

(fn arrive-step ((tx : (Mssql.conn Sql.rw)) (ci : check-in) (room-id : int)) :
  (result arrival desk-error)
  (borrow tx)
  (match (Mssql.exec tx record-arrival ci)
    ((Outcome.Done [a]) (bunk-step tx a {into-room room-id party-size (. ci heads)}))
    ((Outcome.Done _) (Error (Desk-refused "the insert returned no single row")))
    ((Outcome.Refused (Sql.Conflict Uq-arrivals-stay-ref)) (Error Already-arrived))
    ((Outcome.Refused e) (Error (Desk-refused (why e))))
    ((Outcome.Unknown _) (Error Line-dropped))))

(fn desk-text ((o : (Outcome.t arrival (Sql.tx-error desk-error)))) : string
  (match o
    ((Outcome.Done a)
     (^ "arrival "
       (^ (Int.to_string (. a arrival-id)) (^ ", lantern " (Int.to_string (. a lantern))))))
    ((Outcome.Refused (Sql.Rolled-back Already-arrived)) "this party has already arrived")
    ((Outcome.Refused (Sql.Rolled-back Room-full)) "rolled back: the room has no bunks left")
    ((Outcome.Refused (Sql.Rolled-back (Desk-refused m))) (^ "rolled back: refused by " m))
    ((Outcome.Refused (Sql.Rolled-back Line-dropped)) "rolled back: the line dropped")
    ((Outcome.Refused (Sql.Tx-failed _)) "the transaction did not start")
    ((Outcome.Unknown _) "in doubt: look the party up before trying again")))

(fn check-in-at ((c : (Mssql.conn Sql.rw)) (ci : check-in) (room-id : int)) :
  (Outcome.t arrival (Sql.tx-error desk-error))
  (borrow c)
  (Mssql.transaction c
    (lambda ((tx : (Mssql.conn Sql.rw))) (let ((r (arrive-step tx ci room-id)) (_ tx)) r))))

(fn first-fit ((rooms : (list room)) (heads : int)) : (option room)
  (List.find? (lambda ((r : room)) (>= (. r free) heads)) rooms))

(val texts : (list string)
  [(Mssql.text-of rooms-query)
   (String.concat "," (Mssql.param-names rooms-query))
   (Mssql.text-of record-arrival)
   (String.concat "," (Mssql.param-names record-arrival))
   (Mssql.text-of take-bunks)
   (String.concat "," (Mssql.param-names take-bunks))
   (Mssql.text-of sweep-holds)
   (String.concat "," (Mssql.param-names sweep-holds))])

(val deployments : Deploy.table
  (Deploy.table ~dev:
    (Deploy.dev-settings ~host:
      "localhost"
      ~port:
      1433
      ~database:
      "hutdesk_dev"
      ~user:
      "desk"
      ~password_env:
      "HUTDESK_DB_PASSWORD_DEV")
    ~test:
    (Deploy.test-settings ~host:
      "localhost"
      ~port:
      1433
      ~database:
      "hutdesk_test"
      ~user:
      "desk"
      ~password_env:
      "HUTDESK_DB_PASSWORD_TEST")
    ~staging:
    Deploy.no-staging
    ~prod:
    (Deploy.prod-settings ~host:
      "db.example.invalid"
      ~port:
      1433
      ~database:
      "hutdesk"
      ~user:
      "desk"
      ~password_env:
      "HUTDESK_DB_PASSWORD_PROD")))

(fn error-line ((e : Deploy.error)) : string
  (Format.to-string Deploy.pp-error e))

(fn evening ((c : (Mssql.conn Sql.rw))) : (list string)
  (borrow c)
  (let ((party {stay-ref "stay-2207" heads 3 cash 4500 dog false}))
    (match (Mssql.fetch c rooms-query {at-hut 3})
      ((Ok rooms)
       (match (first-fit rooms (. party heads))
         ((Some r) [(^ (. r label) (^ ": " (desk-text (check-in-at c party (. r room-id)))))])
         (None ["no room has three bunks free"])))
      ((Error _) ["the room list failed"]))))

(fn run-db ((env : Eio.env) (cfg : Mssql.config)) : (list string)
  (Eio.Switch.run
    (lambda ((sw : Eio.sw))
      (match (Mssql.connect sw (Eio.Stdenv.net env) (Eio.Stdenv.clock env) cfg)
        ((Ok c) (let ((out (evening c))) (do (Mssql.close c) out)))
        ((Error _) ["connect: failed"])))))

(fn trust-of ((args : (list string))) : (option Mssql.trust)
  (match args
    ([_] (Some Mssql.Ca-bundle))
    ([_ "--fingerprint" fp] (Some (Mssql.Fingerprint fp)))
    (_ None)))

(fn on-settings ((env : Eio.env) (s : (Deploy.settings e))) : (list string)
  (match (trust-of (Array.to_list Sys.argv))
    ((Some trust)
     (match (Mssql.config-of env ~tls: Mssql.Required ~trust: trust s)
       ((Ok cfg) (run-db env cfg))
       ((Error e) [(error-line e)])))
    (None ["usage: mssql-hut-desk [--fingerprint sha256:<hex>]"])))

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

(test "the room list keeps its brackets and the doubled quote inside N'..'"
  (and
    (= (Mssql.text-of rooms-query)
      "select [r].[room_id], [r].[label], [r].[bunks] - [r].[taken] as free from [rooms] r where [r].[hut_id] = @p1 and [r].[label] not like N'Warden''s%' order by free desc")
    (= (Mssql.param-names rooms-query) ["hut_id"])))

(test "a room row decodes; a NULL free count is an error and never zero bunks"
  (and (match
         (room-of-sql
           (Sql.row-of-list
             [(tuple "room_id" (Some "31"))
              (tuple "label" (Some "Loft"))
              (tuple "free" (Some "5"))]))
         ((Ok r) (= (first-fit [r] 3) (Some r)))
         ((Error _) false))
    (match
      (room-of-sql
        (Sql.row-of-list
          [(tuple "room_id" (Some "32")) (tuple "label" (Some "Byre")) (tuple "free" None)]))
      ((Error (Sql.Null-column "free")) true)
      (_ false))))

(test "taking bunks names @heads twice and sends it once, as @p1"
  (and (= (Mssql.param-names take-bunks) ["heads" "room_id"])
    (= (Mssql.text-of take-bunks)
      "update rooms set taken = taken + @p1 where room_id = @p2 and bunks - taken >= @p1")))

(test
  "the check-in types: string nvarchar(max), int bigint, Decimal.cents decimal(19,2), bool bit, Date.t date"
  (and
    (= check-in-sql-types
      [(tuple "stay_ref" (Sql.Nvarchar None))
       (tuple "heads" (Sql.Int Sql.I8))
       (tuple "cash_paid" (Sql.Decimal 19 2))
       (tuple "with_dog" Sql.Bit)])
    (= sweep-sql-types [(tuple "hut_id" (Sql.Int Sql.I8)) (tuple "today" Sql.Date)])
    (= (Mssql.text-of record-arrival)
      "insert into arrivals (stay_ref, heads, cash_paid, with_dog) output inserted.arrival_id, inserted.lantern_tag values (@p1, @p2, @p3, @p4)")))

(test "the sweep's locals @cutoff and @released are no parameters; its rows are the final select"
  (and (= (Mssql.param-names sweep-holds) ["today" "hut_id"])
    (= (Mssql.text-of sweep-holds)
      "declare @cutoff date = dateadd(day, -2, @p1);\ndelete from holds where hut_id = @p2 and placed_on < @cutoff and settled = 0;\ndeclare @released int = @@rowcount;\nselect @released as released, (select count(*) from holds where hut_id = @p2) as remaining")
    (match
      (swept-of-sql
        (Sql.row-of-list [(tuple "released" (Some "2")) (tuple "remaining" (Some "9"))]))
      ((Ok s) (and (= (. s released) 2) (= (. s remaining) 9)))
      ((Error _) false))))

(test "an index name decodes like a constraint name"
  (and (match (arrival-conflict-of-sql "IX_arrivals_lantern_tag")
         ((Some Ix-arrivals-lantern) true)
         (_ false))
    (match (arrival-conflict-of-sql "UQ_arrivals_stay_ref")
      ((Some Uq-arrivals-stay-ref) true)
      (_ false))
    (match (arrival-conflict-of-sql "PK_arrivals")
      ((Some Pk-arrivals) true)
      (_ false))
    (match (arrival-conflict-of-sql "CK_arrivals_heads")
      (None true)
      (_ false))))

(test "a full room rolls the arrival back; a second arrival is refused; a lost line is in doubt"
  (and
    (= (desk-text (Outcome.Refused (Sql.Rolled-back Room-full)))
      "rolled back: the room has no bunks left")
    (= (desk-text (Outcome.Refused (Sql.Rolled-back Already-arrived)))
      "this party has already arrived")
    (= (desk-text (Outcome.Unknown (Sql.Tx-failed (Sql.Connection "eof"))))
      "in doubt: look the party up before trying again")
    (= (desk-text (Outcome.Done {arrival-id 5 lantern 12})) "arrival 5, lantern 12")))
