(** The static query pass: phase [sql], run by [Driver.analyse] after the Once
    pass on every file that typed and {!mentions} [Sql.]. It reads [Tast] and never rewrites it.

    At every application of [Sql.read-query] / [Sql.write-query] (a bare reference, passed as a
    value, and an application to fewer than all its arguments (3 / 4) are [sql/non-literal]):
    - the text argument must be a string literal ([Lit (LString s)], a [let]-bound literal is not
      one), else [sql/non-literal]; an empty or whitespace text is [sql/empty-text];
    - the params argument's type is [(-> p ..)]: [p] must be a record of the file (module bodies
      included) or of an imported .nli, or [unit], else [sql/params-not-record]. The record's wire
      names (a field's [(key "..")], else its name) are the placeholders it declares;
    - a placeholder ([Sql_text.rewrite]) with no field is [sql/param-missing], a field that is no
      placeholder [sql/param-unreferenced];
    - a [$N] positional placeholder is [sql/bad-placeholder]; a read text with a write keyword
      ([Sql_text.write_keyword]) is [sql/mode-mismatch].
    An application of [Sql.exec-count] whose query is an inline [Sql.write-query] literal, or a [Var] naming a
    same-file top-level [val] bound to one, with a text that is not [Sql_text.counted] is [sql/no-count]; a query
    whose text is not visible (a parameter, anything else) is accepted.
    The [Mssql.read-query] / [write-query] / [batch-query] applications (4 / 5 / 5 arguments: text, params,
    parameter types, rows[, conflicts]) get the twins over the T-SQL lexer ([Sql_text.tsql_*]): the same literal and
    params rules with declared locals and [@@names] excluded; a placeholder or local named [@pN] is [sql/bad-placeholder]
    (the positional rewrite owns it); [Sql_text.tsql_kind] [`Ddl] or [`Refused] is [sql/unsupported-feature] in every
    kind; a read-query that is not [`Read], or a write-query that is [`Read] or [`Batch], is [sql/mode-mismatch]; an
    [Sql.Unsupported "name"] in the types (the list, or a same-file val it names) is [sql/unsupported-type]; and
    [Nl_rt_mssql.exec_count] over a visible text that is not [Sql_text.tsql_counted] is [sql/no-count].
    Every message is at most 160 bytes: names are clipped with an ellipsis. *)

val mentions : Tast.file -> bool
(** Some root expression references a prelude [Sql] value (an item shimmed into [Nl_rt.Sql] or
    [Nl_rt_sql]), or an Mssql one ([Nl_rt.Sql], [Nl_rt_mssql]). False for every file that never says [Sql.] or [Mssql.]. *)

val check_file : Tast.file -> Diag.t list
(** Sorted by [Diag.sort]. *)

(** {1 Helpers the route pass shares ([Route_check])} *)

val prelude_ml : Tast.expr -> string option
(** The OCaml name of a prelude value reference. *)

val unwrap : Tast.expr -> Tast.expr
(** Coercions and [unsafe_sendable] looked through. *)

val clip : int -> string -> string
val roots : Tast.file -> Tast.expr list

val records : Tast.file -> (Ty.path * (string * string) list) list
(** The record types of the file and its imports: (field name, wire name). *)

val top_vals : Tast.file -> (string list * Tast.expr) list

val ptypes_literal : (string list * Tast.expr) list -> Tast.expr -> ((string * Tast.expr) list, string) result
(** a query's sqltype list as written, every element (tuple "NAME" TYPE) with a literal name,
    inline or the body of the same-file top-level val its resolved path names; [Error why] otherwise. *)

(* the top-level vals (module bodies included) with (sql-unchecked KIND "reason") attributes: path, body,
   (KIND, reason). *)
val unchecked_items : Tast.file -> (string list * Tast.expr * (string * string) list) list
val is_query_val : Tast.expr -> bool

(* the query constructor applications of an expression, at any depth *)
val query_apps : Tast.expr -> int

(* the nodes one (sql-unchecked ..) escapes: the val body, its constructor application and its text *)
val escaped_nodes : Tast.expr -> Tast.expr list

(* [sql/policy-shape] for a staff/principal TYPE of an imported policy that names no type of the file or its imports;
   [sql/unchecked-reason] for an (sql-unchecked ..) val not bound to a query constructor. Phase [sql]. *)
val policy_items : Tast.file -> Diag.t list

val lookup : (string list * Tast.expr) list -> Tast.file -> string list -> Tast.expr option

val record_fields : Tast.file -> (Ty.path * (string * string * string) list) list
(** as {!records} with each field's written type ("Staff.email"; "" when not a plain name). *)

val query_ctor_ml : string -> bool

(* the offset of the first byte of a T-SQL text, outside its string literals, that is not
   printable ASCII, TAB, LF or a CR before an LF *)
val tsql_bad_byte : string -> int option
