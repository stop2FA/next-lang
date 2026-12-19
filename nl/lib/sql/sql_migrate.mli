(* Migrations, the pure half: the file set and its order, the
   MSSQL GO splitter and the Postgres statement splitter over the lexer twins of Sql_text, the batch
   classifier, the plan with its refusals and warnings, the journal texts, the approval rule and the apply
   and status protocols over a record of operations. Nothing here connects: nl-sql supplies the
   operations; the unit tests supply scripted ones. *)

type dialect = Pg | Mssql

type file = { name : string; number : int; bytes : string; sha256 : string }
(** [name] is the file's basename without [.sql] ([001-create-accounts]); [number] its numeric prefix;
    [bytes] the file's bytes after one leading UTF-8 byte-order mark is stripped (the text sent);
    [sha256] the lowercase hex sha256 of [bytes] (after the BOM strip). Any other byte change, a
    line-ending change included, is a change. *)

val parse_files : (string * string) list -> (file list, Diag.t list) result
(** [(basename, bytes)] pairs to files sorted by number. Refusals: a basename not matching
    [^[0-9]{3,18}-[a-z0-9][a-z0-9-]*\.sql$] (or longer than 200 bytes; a number of more than 18 digits
    has its own message) is [sql/migration-name]; bytes that
    are not UTF-8 after the BOM strip are [sql/migration-encoding]; two files with one number, or a
    number missing between the lowest and the highest given, is [sql/migration-order] (one diagnostic
    per gap, numbers at the files' own digit width, at least 3). *)

val tsql_batches : string -> (string list, Diag.t) result
(** The T-SQL text split at each line-alone [GO] of [Sql_text.tsql_tokens] (a [GO] inside a string
    literal or a block comment is no split; this differs from sqlcmd's purely line-based rule). Each
    batch is the source slice from after the previous [GO] line to the next [GO], verbatim; a batch
    with no statement (no token, or only [;]) is dropped ([plan] refuses one before a [GO]: [sql/migration-empty]). A [GO n] with
    [n <> 1] ([GO 0] included) is [sql/migration-batch]. *)

val pg_statements : string -> string list
(** The Postgres text split at each [;] that [Sql_text.tokens] reads as a separator at paren depth 0
    (strings, quoted names, comments and dollar quotes respected; a [begin atomic] body of a
    [create function|procedure] is not split), each statement trimmed, empty ones dropped. *)

type kind = [ `Ddl | `Dml | `Mixed | `Module | `Other | `Nontx of string | `Tx_control of string ]

val batch_kind : dialect -> string -> kind
(** MSSQL: one batch. A batch whose first statement is [create|alter|create or alter] +
    [procedure|proc|function|trigger|view] is [`Module] (its body is not scanned); a statement after a
    [begin … end] module body, or a module head that is not the batch's first statement, is
    [`Mixed] (a body of [begin try … end try begin catch … end catch] with no outer [begin … end] is one
    block). Otherwise, at paren depth 0: [`Tx_control] ([begin tran|transaction|distributed],
    [save tran], [commit], [rollback], a [set] option list naming [implicit_transactions] or
    [ansi_defaults], on or off); [`Nontx] ([create|alter|drop database], [create|alter|drop
    fulltext], [backup], [restore], [reconfigure], [use]: the session's database); a DDL head ([create|alter|drop]) and a DML head
    ([insert|update|delete|merge], not after [on], [for], [of], ...) together are [`Mixed]; a
    [set <option>[, <option>…] on|off] (options joined by [,]; [identity_insert] takes a dotted object
    name; never two bare words in a row, so [set dateformat dmy] is no option list) is a whole statement
    (the word after it starts the next one); a
    [grant|revoke|deny] permission list (up to [on|to|from]) holds no DDL, DML or module head;
    [truncate], [grant], [revoke], [deny], [select], other [set]s, [declare], [if], [print], [exec]
    are [`Other] and add nothing to the kind.
    Postgres: the whole text, statement by statement ([pg_statements]); [`Tx_control] for a statement
    [begin], [start transaction], [commit], [end], [rollback], [abort], [savepoint], [release],
    [prepare transaction]; [`Nontx] for [create|drop|reindex … concurrently], [alter table … detach
    partition … concurrently], [reindex database|system],
    [vacuum], [create|drop database], [create|drop tablespace], [alter system],
    [create|alter|drop subscription], [cluster] without a table, [commit|rollback prepared],
    [discard all], [copy … from stdin|to stdout], and the session settings [set [session] search_path|role]
    and [set session authorization] ([set local …] is allowed: it ends with the file's transaction); [create [or replace] function|procedure|trigger|view|
    rule] is [`Module]; a file holding DDL and DML is [`Mixed] (legal on Postgres: one transaction). *)

val kind_text : kind -> string

type batch = { text : string; kind : kind }

type plan = { dialect : dialect; files : (file * batch list) list; refusals : Diag.t list }
(** [refusals] are the Error diagnostics of [plan]; [apply] refuses a plan that has any. *)

val plan : dialect -> file list -> plan * Diag.t list
(** Per file: Postgres one batch (the file, one transaction); MSSQL the [tsql_batches], all in one
    transaction. Refusals: [sql/migration-lex] (the file ends inside a string, quoted name, dollar
    quote or block comment: the lexer ran to the end of the file; the file gets no batches);
    [sql/migration-empty] (a file with no statement, or an MSSQL batch before a [GO] that holds only
    whitespace and comments: Postgres answers an empty query with a reply pgx leaves half read; the
    text after the last [GO] may be empty); [sql/migration-batch] ([GO n]); [sql/migration-mix] (MSSQL
    only: a [`Mixed] batch); [sql/migration-nontx] ([use] and the Postgres session settings have their own wording: the
    journal row would be written elsewhere; use [set local]); [sql/migration-tx] (the file's own
    transaction control).
    Warnings: [sql/migration-backfill] (more than 20 [update <t> … where <col> = <literal>] of one
    table in one file); [sql/migration-enum-value] (Postgres [alter type … add value]). *)

val plan_text : plan -> string

(** {1 The journal} *)

type value = Text of string | Int of int | Null

type row = { name : string; sha256 : string; env : string; approver : string option; batches : int }

val journal_ddl : dialect -> string
val journal_exists_query : dialect -> string
val journal_select : dialect -> string
(** Columns [name, sha256, env, approver, batches], ordered by name. *)

val journal_insert : dialect -> database:string -> row -> string * value list
(** The parameterised insert ([$1..$5] / [@p1..@p5]) and its values in order. On SQL Server the text
    first throws (error 50000) unless [db_name()] is [@p6] and [@@trancount] is 1, and the values gain
    [Text database] as the sixth: a file's dynamic [use], [commit] or implicit transactions cannot
    land the row in another database or leave it uncommitted (the throw rolls the file back).
    [database] is ignored on Postgres (a session cannot switch databases). *)

(** {1 Environment and approval} *)

val approval :
  env:string -> approval_env:string option -> getenv:(string -> string option) -> (string option, Diag.t) result
(** [--env prod] without [--approval-env] is [sql/migration-approval]; a named variable that is unset
    or empty is [sql/migration-approval]; otherwise [Some "<VAR> sha256:<hex of the value>"]. The
    value itself is never returned, kept or put in a message. *)

val env_allowed : env:string -> under_test:bool -> (unit, Diag.t) result
(** Under the test marker only [test] runs ([sql/migration-env]). *)

val plan_files : dialect -> (string * string) list -> (plan * Diag.t list, Diag.t list) result
(** [parse_files], then [plan]. *)

val preflight :
  mode:[ `Apply | `Status ] ->
  env:string ->
  approval_env:string option ->
  password_env:string ->
  getenv:(string -> string option) ->
  under_test:bool ->
  dialect ->
  (string * string) list ->
  (string option * plan * Diag.t list, Diag.t list) result
(** The pure checks of [nl-sql migrate apply|status], run before anything connects, in this order: the
    approval ([`Apply] only: an [approval_env] equal to [password_env] is [sql/migration-approval],
    then [approval]), the test marker ([env_allowed]), then the files ([plan_files]:
    any refusal returns every diagnostic of the plan). [Ok (approver, plan, diagnostics)]: the
    diagnostics are the plan's warnings. *)

(** {1 Apply and status} *)

type ops = {
  journal_exists : unit -> (bool, string) result;  (** by catalog, never by catching a read error *)
  create_journal : unit -> (unit, string) result;  (** [journal_ddl], one statement, outside any file's transaction *)
  read_journal : unit -> (row list, string) result;
  with_tx : (unit -> (unit, string) result) -> (unit, string) result;
      (** the runtime's [transaction] around one file's body: begin, run the body, commit on its [Ok];
          on the body's [Error e] roll back and return [Error e] unchanged; any other [Error] is the
          transaction's own (begin or commit refused, the commit in doubt, or the rollback after the body's
          error failed). *)
  exec_batch : string -> (int option, string) result;
  insert_row : row -> (unit, string) result;
}

type report = { applied : string list; skipped : string list }

val apply : ops -> env:string -> approver:string option -> plan -> (report, Diag.t) result
(** Refuses a plan with refusals, and [prod] without an approver, before any operation. Then:
    [journal_exists]; [create_journal] when absent; [read_journal]; refuses [sql/migration-env] (a row
    recorded under another env), [sql/migration-changed] (a recorded file whose sha256 differs),
    [sql/migration-missing] (a recorded name with no file), [sql/migration-order] (a pending file
    numbered below the highest applied); then each pending file in order, inside [with_tx]:
    [exec_batch] per batch, then [insert_row]. On any error the body stops and [with_tx] rolls back:
    [sql/migration-failed] naming the file and the step ("001-x: batch 2 failed: <server message,
    clipped>", "… (rollback failed too)" when [with_tx] reports another error; "001-x: transaction
    failed: …" for a begin or commit failure), and nothing after it runs. An operation error before the
    files is [sql/migration-failed] too. *)

type state = Applied | Changed of { file : string; recorded : string } | Pending | Late | Missing

type status_report = { journal : bool; entries : (string * state) list }

val status : ops -> env:string -> plan -> (status_report, Diag.t) result
(** [journal_exists] false: no journal, every file [Pending], [read_journal] not called. Otherwise the
    rows: [sql/migration-env] on another env; each file [Applied], [Changed], [Pending] or [Late]
    (pending below the highest applied), then each recorded name with no file [Missing]. An operation
    error is [sql/migration-failed], never "pending". *)

val status_text : status_report -> string

val clip : int -> string -> string
(** At most [k] bytes on one line (CR, LF and tab made spaces), never cutting a UTF-8 sequence; an ellipsis marks a cut.
    The CLI clips server messages with it. *)
