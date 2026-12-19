(** nl sql-gen: one module per query of a describe document (nl-sql describe's JSON),
    [<lowerCamel>.nli] + [<lowerCamel>.ml], with the fixed inner names [params], [row], [conflict], [query]. *)

type size = { precision : int; scale : int; maxlen : int }
(** an MSSQL type's sizes from its system_type_name; [maxlen] is -1 for max. *)

type param = { pname : string; ptypname : string; psize : size option  (** [Some] under MSSQL *) }
type column = { cname : string; ctypname : string; notnull : bool; modifier : int  (** -1 under MSSQL *); csize : size option }

type conflict = {
  con_name : string;
  con_kind : string option;  (** [pk], [unique] or [exclusion]; [None] for a bare-name entry *)
  con_columns : string list;  (** the key columns in order; [expr] for an expression key *)
}
(** A describe [conflicts] entry: a JSON string (the name alone) or [{name, kind?, columns?}]. *)

type query = {
  dialect : [ `Pg | `Mssql ];  (** the document's top-level ["dialect"]: ["mssql"], else (absent, ["pg"]) Postgres *)
  file : string;
  name : string option;  (** the kebab module name nl-sql computed; else [name_of_file] of [file] under the root *)
  text : string;  (** the original text, [@name] placeholders and all *)
  write : bool;
  batch : bool;  (** mode ["batch"] (MSSQL only; [write] is true too) *)
  target : string option;
  params : param list;
  columns : column list option;  (** [None]: the statement returns nothing *)
  conflicts : conflict list;
      (** the target's unique constraints and indexes *)
  join_nullable : string list;
      (** the columns [nl-sql describe] made nullable because of an outer join (JSON
          [outer_join_nullable], optional); each query with any gets one [sql/outer-join-nullability] warning *)
}

type describe = { describe_at : string; queries : query list }

val parse : Yojson.Safe.t -> (describe, string) result

val name_of_file : string -> string
(** The kebab name of a query file: [.sql] dropped, camelCase split with [-], lowercased, every other character
    ([/ _ .] included) [-], runs collapsed, no [-] at either end ([shop/getTotal..sql] is [shop-get-total]). *)

val relative : root:string option -> string -> string

val module_of_name : string -> string
(** [blog-posts] is [BlogPosts]; the files are [blogPosts.nli] / [blogPosts.ml]. *)

val file_base_of_name : string -> string

val nl_type_of :
  typname:string -> modifier:int -> notnull:bool ->
  (string * [ `Naive_timestamp | `Numeric_scale ] option, [ `Unsupported ]) result
(** The type map: the nl type of a column ([notnull = false] wraps [(option T)]), with the warning a [timestamp]
    or an unscaled [numeric] carries (both typed [string]). *)

type warning = [ `Naive_timestamp | `Numeric_scale | `Money | `Bp_range ]

val mssql_type_of :
  typname:string -> size:size -> notnull:bool -> (string * warning option, [ `Unsupported ]) result
(** The MSSQL type map: bit bool; tinyint..bigint int; n/varchar, n/char, uniqueidentifier, time string;
    decimal/numeric by scale (2 Decimal.cents, 4 Decimal.bp with [`Bp_range], 6 Decimal.micros, other
    string with [`Numeric_scale]); money/smallmoney string with [`Money]; float/real float; date Date.t;
    datetimeoffset Instant.t; datetime2/datetime/smalldatetime string with [`Naive_timestamp]; anything
    else (varbinary, xml, text, ntext, ...) [`Unsupported]. *)

val mssql_sqltype : typname:string -> size:size -> string option
(** a parameter's declared type as an OCaml [Nl_rt.Sql.sqltype] expression (money is
    [Decimal (19, 4)], datetime [Datetime2 3], ...); [None]: no parameter type (a parameter of it is
    [sql/unsupported-type]). *)

val system_type : string -> string * size
(** [nvarchar(50)] is [("nvarchar", maxlen 50)], [decimal(19,4)] precision 19 scale 4, [datetime2(7)] scale 7,
    [varbinary(max)] maxlen -1. *)

val tsql_spelled_tokens : string -> Sql_text.tsql_token list
(** [Sql_text.tsql_tokens] with each word as written (that lexer lowercases them and [Tword] carries no offsets);
    lowercasing its words gives exactly [Sql_text.tsql_tokens]' list (a test pins the agreement). *)

val tsql_targets : string -> string list
(** The DML targets of a T-SQL text, in order, without repeats, spelled as written; [top (n) [percent]] after the
    verb is skipped. An alias as the target is not resolved. *)

type shape

val neither_msg : string
(** The [sql/describe-failed] text for a query that is neither a read nor a write ({!Sql_text.statement}). *)

val shape : root:string option -> query -> (shape * Diag.t list, Diag.t list) result
(** One query's module, with its warnings ([sql/naive-timestamp], [sql/numeric-scale], [sql/float-column]), or
    its [sql/unsupported-type] errors. *)

val module_pair : source:string -> stamp:string -> shape -> string * string
(** The [.nli] and [.ml] texts; [source] is the describe file's basename, [stamp] its [describe_at]. *)

val run :
  source:string -> describe:Yojson.Safe.t -> out:string -> authed:(string * string) list -> root:string option ->
  (Diag.t list, Diag.t list) result
(** Write every query's module under [out]. [Ok warnings]; [Error ds] when any error: [sql/unauthed-query]
    ([authed] pairs a directory with a placeholder name that every query under it must contain) and
    [sql/name-clash] write nothing; [sql/unsupported-type] leaves only that query out. *)

val outer_join_nullable : string -> (string * string option * bool) list -> bool list * string list
(** Given a query text and its result columns (name, source relation name from the
    catalog, NOT NULL flag), the NOT NULL flags an outer join leaves and the names it made nullable. With no depth-0
    [left]/[right]/[full] [[outer]] [join], unchanged. With only [left] joins, a column keeps its flag when its
    relation is the first depth-0 [from] relation (unquoted, last dotted segment, alias ignored) and that relation is
    not joined again (a self-join); every other column is nullable. With a [right] or [full] join, or when the first
    relation cannot be told (a subquery, a function, a quoted or lateral name), every column is nullable. *)

val outer_join_warning : file:string -> string list -> Diag.t
(** The one [sql/outer-join-nullability] warning of a query, naming the columns made nullable. *)
