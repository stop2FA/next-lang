nl-sql migrate: plan is pure, it reads the files and never connects. status and apply connect, so no
status or apply line below gets past its pure checks: each names the unreachable host nowhere.invalid and an
unset password variable, and is refused (exit 1) by a pure check that runs before any connection: the
approval, the test marker, the plan.

MSSQL: a mixed batch (alter + update), a GO 5, the file's own transaction, a procedure whose body updates (passes), a
comment-only file, a comment left open at the end of the file, a `use` (the journal row would follow it to another
database), `set implicit_transactions` (it changes how the runner's transaction nests), and a clean file.

  $ nl-sql migrate plan --dialect mssql mssql/*.sql
  001-create  sha256:e2d1970e1046  2 batches: ddl, ddl
  002-tier  sha256:19eed13b695a  1 batch: mixed
  003-repeat  sha256:63784bc1c4e8  0 batches
  004-own-commit  sha256:48c59cf36d8f  1 batch: tx-control (begin tran)
  005-procedure  sha256:6acf17396e5d  1 batch: module
  006-empty  sha256:61bb6af43ab7  0 batches
  007-open-comment  sha256:6bccad181940  0 batches
  008-use  sha256:d49833530fff  2 batches: nontx (use), ddl
  009-implicit  sha256:2bbca68c7b97  2 batches: tx-control (set implicit_transactions), ddl
  002-tier.sql:1:1 error sql/migration-mix: batch 1 of 002-tier mixes `alter table` with `update`; SQL Server compiles a batch as one unit — split with GO
  003-repeat.sql:1:1 error sql/migration-batch: 003-repeat: `GO 5` repeats are not supported; write the statement five times or a loop
  004-own-commit.sql:1:1 error sql/migration-tx: 004-own-commit: the file controls its own transaction; the runner wraps each file — remove `begin tran`
  006-empty.sql:1:1 error sql/migration-empty: 006-empty: the file has no statement
  007-open-comment.sql:1:1 error sql/migration-lex: 007-open-comment: unterminated string or comment at end of file
  008-use.sql:1:1 error sql/migration-nontx: 008-use: `use` switches databases inside the run; the journal row would be written elsewhere
  009-implicit.sql:1:1 error sql/migration-tx: 009-implicit: the file controls its own transaction; the runner wraps each file — remove `set implicit_transactions`
  [1]

  $ nl-sql migrate plan --dialect mssql mssql/001-create.sql
  001-create  sha256:e2d1970e1046  2 batches: ddl, ddl

Postgres: the alter + update file is legal (one transaction), the file's own begin/commit, a function whose body
updates (passes), a comment-only file, a string left open, a statement that cannot run in a transaction, the
enum-value warning, and a session-level `set search_path` (it outlives the file's transaction).

  $ nl-sql migrate plan pg/*.sql
  001-create  sha256:ccb66666169e  1 batch: ddl
  002-tier  sha256:52027b5b9f0b  1 batch: mixed
  003-own-commit  sha256:61d409280a8e  1 batch: tx-control (begin)
  004-function  sha256:0c10b0e52212  1 batch: module
  005-empty  sha256:24401474b0b6  0 batches
  006-open-string  sha256:69eaf180f121  0 batches
  007-concurrently  sha256:d4a9a6e83806  1 batch: nontx (create index concurrently)
  008-enum  sha256:3db637a09790  1 batch: ddl
  009-search-path  sha256:789c0792c51d  1 batch: nontx (set search_path)
  003-own-commit.sql:1:1 error sql/migration-tx: 003-own-commit: the file controls its own transaction; the runner wraps each file — remove `begin`
  005-empty.sql:1:1 error sql/migration-empty: 005-empty: the file has no statement
  006-open-string.sql:1:1 error sql/migration-lex: 006-open-string: unterminated string or comment at end of file
  007-concurrently.sql:1:1 error sql/migration-nontx: 007-concurrently: `create index concurrently` cannot run inside a transaction; apply it by hand
  008-enum.sql:1:1 warning sql/migration-enum-value: 008-enum: `alter type … add value`: the new value is usable only from the next migration
  009-search-path.sql:1:1 error sql/migration-nontx: 009-search-path: `set search_path`: a session setting outlives the file's transaction; use `set local`
  [1]

A file name outside NNN-name.sql is refused before any plan:

  $ cp pg/001-create.sql 1-bad.sql && nl-sql migrate plan 1-bad.sql
  1-bad.sql:1:1 error sql/migration-name: `1-bad.sql`: a migration file is NNN-name.sql (three or more digits, a dash, then a-z, 0-9 and dashes)
  [1]

apply --env prod without --approval-env: the approval refusal, not a connection error (nothing connects).
The approval variable may not be the password variable either.

  $ nl-sql migrate apply --dialect mssql --env prod --tls off --host nowhere.invalid --port 1433 --user u --database d --password-env NL_MIGRATE_NO_PASSWORD mssql/001-create.sql
  <migrate>:1:1 error sql/migration-approval: production migrations need a recorded approval: --approval-env VAR
  [1]

  $ nl-sql migrate apply --env prod --approval-env NL_MIGRATE_NO_APPROVAL --host nowhere.invalid --port 5432 --user u --database d --password-env NL_MIGRATE_NO_PASSWORD pg/001-create.sql
  <migrate>:1:1 error sql/migration-approval: NL_MIGRATE_NO_APPROVAL is unset or empty
  [1]

  $ nl-sql migrate apply --env prod --approval-env NL_MIGRATE_NO_PASSWORD --host nowhere.invalid --port 5432 --user u --database d --password-env NL_MIGRATE_NO_PASSWORD pg/001-create.sql
  <migrate>:1:1 error sql/migration-approval: the approval variable must not be the password variable
  [1]

A bad --trust word is a usage error (exit 2) before the files, the plan or the password are read (nothing connects):

  $ nl-sql migrate status --dialect mssql --env dev --host nowhere.invalid --port 1433 --user u --database d --password-env NL_MIGRATE_NO_PASSWORD --trust bogus mssql/001-create.sql
  nl-sql: --trust bogus: expected ca-bundle, fingerprint:sha256:<hex> or trust-any
  [2]

Under the test marker only --env test runs (Under-test), refused before connecting:

  $ NL_TEST_CHILD=1 nl-sql migrate status --env dev --host nowhere.invalid --port 5432 --user u --database d --password-env NL_MIGRATE_NO_PASSWORD pg/001-create.sql
  <migrate>:1:1 error sql/migration-env: under nl test only --env test runs
  [1]

The plan's refusals stop apply before connecting too:

  $ nl-sql migrate apply --dialect mssql --env dev --tls off --host nowhere.invalid --port 1433 --user u --database d --password-env NL_MIGRATE_NO_PASSWORD mssql/001-create.sql mssql/002-tier.sql
  002-tier.sql:1:1 error sql/migration-mix: batch 1 of 002-tier mixes `alter table` with `update`; SQL Server compiles a batch as one unit — split with GO
  [1]
