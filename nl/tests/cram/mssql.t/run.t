nl-sql describe --dialect mssql: --dry-run prints, per file, the three statements describe would
send (sp_describe_undeclared_parameters, sp_describe_first_result_set, the target's unique constraints and indexes)
over the positional @pN text, quotes doubled. With --dry-run it never connects.

  $ nl-sql describe --dialect mssql --dry-run --host h --port 1 --user u --database d --password-env NL_NONE --root q q/roomsFree.sql q/settleStay.sql
  -- q/roomsFree.sql (name rooms-free, read)
  exec sp_describe_undeclared_parameters @tsql = N'select room_id, label from dbo.rooms where hut_id = @p1 and label <> N''warden''''s'''
  exec sp_describe_first_result_set @tsql = N'select room_id, label from dbo.rooms where hut_id = @p1 and label <> N''warden''''s''', @params = N'<from sp_describe_undeclared_parameters>', @browse_information_mode = 1
  -- parameters: @p1 hut
  -- catalog: not run: no write target
  -- q/settleStay.sql (name settle-stay, write, target [dbo].[stays])
  exec sp_describe_undeclared_parameters @tsql = N'update [dbo].[stays] set settled = @p1 where stay_id = @p2'
  exec sp_describe_first_result_set @tsql = N'update [dbo].[stays] set settled = @p1 where stay_id = @p2', @params = N'<from sp_describe_undeclared_parameters>', @browse_information_mode = 1
  -- parameters: @p1 settled, @p2 stayId
  -- catalog:
  select k.name as name, case k.type when 'PK' then 'pk' else 'unique' end as kind, (select quotename(c.name) from sys.index_columns ic join sys.columns c on c.object_id = ic.object_id and c.column_id = ic.column_id where ic.object_id = k.parent_object_id and ic.index_id = k.unique_index_id and ic.is_included_column = 0 order by ic.key_ordinal for xml path(''), type).value('.', 'nvarchar(max)') as columns from sys.key_constraints k where k.parent_object_id in (object_id(N'[dbo].[stays]')) and k.type in ('PK', 'UQ') union all select i.name as name, 'unique' as kind, (select quotename(c.name) from sys.index_columns ic join sys.columns c on c.object_id = ic.object_id and c.column_id = ic.column_id where ic.object_id = i.object_id and ic.index_id = i.index_id and ic.is_included_column = 0 order by ic.key_ordinal for xml path(''), type).value('.', 'nvarchar(max)') as columns from sys.indexes i where i.object_id in (object_id(N'[dbo].[stays]')) and i.is_unique = 1 and i.is_primary_key = 0 and i.is_unique_constraint = 0 and i.name is not null order by name

nl sql-gen of the MSSQL describe document (a copy of nl/tests/unit/sql/describe-mssql-huts.json): four modules,
the varbinary query left out, the warnings of the type map; the stamp is the document's describe_at.

  $ nl sql-gen --format text --describe describe-mssql-huts.json --out db
  holdBunks.sql:1:1 warning sql/naive-timestamp: parameter `heldUntil` is datetime2 (no time zone): typed string; use datetimeoffset or cast in SQL
  hutSketch.sql:1:1 error sql/unsupported-type: column `sketch` of hutSketch.sql has type varbinary, which has no nl type: cast it in SQL; query left out
  nightsByHut.sql:1:1 warning sql/numeric-scale: column `levy` is decimal(19,4): Decimal.bp, ±100.0000 (beyond: a decode error); for amounts use Decimal.ticks or cast
  partyAccount.sql:1:1 warning sql/float-column: column `card_amount` is float: money in a float; use decimal(…,2) or cast in SQL
  partyAccount.sql:1:1 warning sql/money-column: column `cash_fee` is money: typed string; cast to decimal(19,2) for `Decimal.cents`
  partyAccount.sql:1:1 warning sql/naive-timestamp: column `logged_at` is datetime2 (no time zone): typed string; use datetimeoffset or cast in SQL
  1 errors, 5 warnings
  [1]
  $ ls db
  holdBunks.ml
  holdBunks.nli
  nightsByHut.ml
  nightsByHut.nli
  partyAccount.ml
  partyAccount.nli
  settleStay.ml
  settleStay.nli
  $ cat db/settleStay.nli
  (type params (record (settled : bool) (balance : Decimal.cents) (stay-id : int)))
  (type conflict (| Pk-stays Uq-stays-booking-ref Ix-stays-lantern))
  (val query : (Mssql.query params unit (Sql.write conflict)) (countable))
