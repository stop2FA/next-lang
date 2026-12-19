(type status
  (| Draft Publishing Published Archived (Unknown string)))

(fn status-of-text ((s : string)) : status
  (match s
    ("draft" Draft)
    ("publishing" Publishing)
    ("published" Published)
    ("archived" Archived)
    (_ (Unknown s))))

(fn status-of-sql ((v : Sql.value)) : (result status string)
  (match (Sql.to-string? v)
    ((Some s) (Ok (status-of-text s)))
    (None (Error "status is not text"))))

(fn status-text ((st : status)) : string
  (match st
    (Draft "draft")
    (Publishing "publishing")
    (Published "published")
    (Archived "archived")
    ((Unknown s) s)))

(fn status-to-sql ((st : status)) : Sql.value
  (Sql.of-string (status-text st)))

(type notebook
  (record (notebook-id : int (key "id")) (title : string) (state : status (key "status")))
  (derive sql-row))

(type notebook-key
  (record (id : int))
  (derive sql-params))

(val publish-notebook : (Sql.query notebook-key unit (Sql.write Sql.any-conflict))
  (Sql.write-query "update notebooks set status = 'publishing' where id = @id and status = 'draft'"
    notebook-key-to-sql
    Sql.no-rows
    Sql.any-conflict-of-sql))

(type step
  (| Proceed Stale (Not-published string) In-doubt))

(fn write-error-text ((e : (Sql.write-error c))) : string
  (match e
    ((Sql.Conflict _) "unique constraint")
    ((Sql.Check n) (^ "check " n))
    ((Sql.Foreign-key n) (^ "foreign key " n))
    ((Sql.Not-null n) (^ "not null " n))
    ((Sql.Failed _) "server error")))

(fn decide ((o : (Outcome.t int (Sql.write-error c)))) : step
  (match o
    ((Outcome.Done 1) Proceed)
    ((Outcome.Done 0) Stale)
    ((Outcome.Done n) (Not-published (^ "matched " (^ (Int.to_string n) " rows: id is not a key"))))
    ((Outcome.Refused e) (Not-published (write-error-text e)))
    ((Outcome.Unknown _) In-doubt)))

(fn step-text ((s : step)) : string
  (match s
    (Proceed "publishing: hand it to the renderer")
    (Stale "stale: another writer moved it first; reread the row")
    ((Not-published m) (^ "not published: " m))
    (In-doubt "in doubt: reread the row before retrying")))

(fn publish ((c : (Sql.conn Sql.rw)) (id : int)) : step
  (borrow c)
  (decide (Sql.exec-count c publish-notebook {id id})))

(val texts : (list string)
  [(Sql.text-of publish-notebook) (String.concat "," (Sql.param-names publish-notebook))])

(val deployments : Deploy.table
  (Deploy.table ~dev:
    (Deploy.dev-settings ~host:
      "localhost"
      ~port:
      5432
      ~database:
      "notes_dev"
      ~user:
      "notes"
      ~password_env:
      "NOTES_DB_PASSWORD_DEV")
    ~test:
    (Deploy.test-settings ~host:
      "localhost"
      ~port:
      5432
      ~database:
      "notes_test"
      ~user:
      "notes"
      ~password_env:
      "NOTES_DB_PASSWORD_TEST")
    ~staging:
    Deploy.no-staging
    ~prod:
    (Deploy.prod-settings ~host:
      "db.example.invalid"
      ~port:
      5432
      ~database:
      "notes"
      ~user:
      "notes"
      ~password_env:
      "NOTES_DB_PASSWORD_PROD")))

(fn error-line ((e : Deploy.error)) : string
  (Format.to-string Deploy.pp-error e))

(fn on-conn ((c : (Sql.conn Sql.rw))) : (result string unit)
  (let ((line (step-text (publish c 1)))
        (_ c))
    (Ok line)))

(fn run-db ((env : Eio.env) (cfg : Sql.config)) : (list string)
  (match (Sql.pool (Eio.Stdenv.net env) cfg 1)
    ((Ok p)
     (let
       ((out (match (Sql.with-conn p on-conn)
               ((Ok line) [line])
               ((Error _) ["connection failed"]))))
       (do (Sql.close-pool p) out)))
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

(fn notebook-row ((st : (option string))) : Sql.row
  (Sql.row-of-list
    [(tuple "id" (Some "7")) (tuple "title" (Some "garden notes")) (tuple "status" st)]))

(test "the transition is guarded by the status it moves from, and binds id by name"
  (and
    (= (Sql.text-of publish-notebook)
      "update notebooks set status = 'publishing' where id = $1 and status = 'draft'")
    (= (Sql.param-names publish-notebook) ["id"])))

(test "a known status decodes to its constructor"
  (match (notebook-of-sql (notebook-row (Some "published")))
    ((Ok b) (and (= (. b notebook-id) 7) (= (status-text (. b state)) "published")))
    ((Error _) false)))

(test "a status another writer added decodes as (Unknown s), not a failure"
  (match (notebook-of-sql (notebook-row (Some "weird")))
    ((Ok b) (match (. b state) ((Unknown s) (= s "weird")) (_ false)))
    ((Error _) false)))

(test "a NULL status is a decode error"
  (match (notebook-of-sql (notebook-row None))
    ((Error (Sql.Null-column "status")) true)
    (_ false)))

(test "the hooks round-trip every named status"
  (List.for_all
    (lambda ((st : status)) (= (status-text (status-of-text (status-text st))) (status-text st)))
    [Draft Publishing Published Archived]))

(test "one row changed proceeds; zero rows is stale, never success"
  (and (= (step-text (decide (Outcome.Done 1))) "publishing: hand it to the renderer")
    (= (step-text (decide (Outcome.Done 0))) "stale: another writer moved it first; reread the row")
    (= (step-text (decide (Outcome.Done 3))) "not published: matched 3 rows: id is not a key")))

(test "a refused write is not published; a lost connection is in doubt"
  (and
    (= (step-text (decide (Outcome.Refused (Sql.Check "notebooks_status_check"))))
      "not published: check notebooks_status_check")
    (= (step-text (decide (Outcome.Unknown (Sql.Failed (Sql.Connection "eof")))))
      "in doubt: reread the row before retrying")))
