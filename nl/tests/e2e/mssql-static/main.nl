(type hold (record (night : Date.t) (party : int) (note : string)) (derive sql-params))

(type held (record (hold-id : (option int) (key "hold_id")) (left : (option int) (key "bunks_left"))) (derive sql-row))

(val hold-query : (Mssql.query hold held (Sql.write Sql.any-conflict))
  (Mssql.batch-query
    "declare @cap int = (select bunks from dbo.huts where hut_id = 3);\ninsert into dbo.holds (night, party_id, note) values (@night, @party, @note);\nselect cast(scope_identity() as int) as hold_id, @cap - (select count(*) from dbo.holds where night = @night) as bunks_left"
    hold-to-sql hold-sql-types held-of-sql Sql.any-conflict-of-sql))

(type party-ask (record (leader : string) (after : Instant.t)) (derive sql-params))

(type party-row (record (party-id : int (key "party_id")) (members : int (key "size")) (warden-note : (option string) (key "note")) (deposit : Decimal.cents) (dog : bool)) (derive sql-row))

(val parties-query : (Mssql.query party-ask party-row Sql.read)
  (Mssql.read-query
    "select party_id, size, note, deposit, dog from dbo.parties where leader = @leader and booked_at > @after and note <> N'warden''s @desk'"
    party-ask-to-sql party-ask-sql-types party-row-of-sql))

(type merge (record (into-party : int (key "keep")) (from-party : int (key "drop"))) (derive sql-params))

(val merge-query : (Mssql.query merge unit (Sql.write Sql.any-conflict))
  (Mssql.write-query "update [dbo].[holds] set [party_id] = @keep where [party_id] = @drop and @drop <> @keep" merge-to-sql merge-sql-types
    Sql.no-rows Sql.any-conflict-of-sql))

(val config : Mssql.config
  (lint-allow secret-literal "the e2e case's own dummy password; nothing connects")
  (Mssql.make-config ~host:"db.invalid" ~port:1433 ~user:"nl" ~password:(Secret.of-string "unused") ~database:"huts" ~tls:Mssql.Required
    ~trust:Mssql.Trust-any))

(fn query-lines ((name : string) (text : string) (names : (list string))) : (list string)
  [(^ name (^ ": " text)) (^ name (^ " params: " (match names ([] "(none)") (_ (String.concat "," names)))))])

(val lines : (list string)
  (List.concat
    [(query-lines "batch" (Mssql.text-of hold-query) (Mssql.param-names hold-query))
     (query-lines "read" (Mssql.text-of parties-query) (Mssql.param-names parties-query))
     (query-lines "write" (Mssql.text-of merge-query) (Mssql.param-names merge-query))]))

(fn main ((env : Eio.env)) : unit
  (let ((_ config))
    (Eio.Flow.copy_string (String.concat "\n" (List.append lines [""])) (Eio.Stdenv.stdout env))))
