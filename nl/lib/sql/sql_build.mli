(** The [(sql-queries POLICY (principal MOD)? (query NAME qattr* statement)+)] form:
    its surface grammar, its parser and its validation against a loaded policy item and schema snapshot. A
    [checked] query has every table, alias, column and parameter resolved and typed; nothing here prints SQL. *)

type family = Integer | Bit | Character | Datetime | Binary

type nty = { family : family; base : string; nullable : bool }
(** A neutral column type from the snapshot: [base] the snapshot's base type name lowercased ("nvarchar",
    "int"); [nullable] the column's flag, or for a parameter: assigned to a nullable column or tested by is-null. *)

(** {1 The validated tree} Names of tables and columns are the snapshot's spelling. *)

type table = { tname : string; cls : cls }

and cls =
  | Tenant of string  (** owner column *)
  | Owned of (string * string * table) list  (** via column, the parent's key column, parent; a link: all vias *)
  | Global
  | Global_read of string list  (** the listed columns (a tenant or owned table is never this) *)

type col = { alias : string; table : table; cname : string; cty : nty }

type value =
  | Col of col
  | Param of string  (** the placeholder without [@] ("group_id"); its type is in {!params} *)
  | Text of string * nty  (** a [(text ..)] constant and the type of the column it meets *)
  | Int of int32
      (** a non-negative constant in the range of the column it meets: tinyint 0 .. 255, smallint 0 .. 32767,
          int and bigint 0 .. 2147483647 (the 32-bit bound of the tree), bit 0 or 1 *)
  | Null
  | Now
  | New of string  (** the step local, mapped ("new_group") *)
  | Login_id

type cmp = Eq | Ne | Lt | Le | Gt | Ge

type pred =
  | Cmp of cmp * value * value
  | Is_null of value
  | Not_null of value
  | In of value * value list
  | And of pred list
  | Or of pred list
  | Not of pred
  | Exists of source * pred option

and source = { first : string * table; joins : join list }
and join = { kind : [ `Inner | `Left ]; jalias : string; jtable : table; on : col * col }  (** on: the joined side first *)

type expr = E_col of col | E_int of int32 | E_max of col | E_min of col
type item = { field : string; expr : expr }
type dir = Asc | Desc

type written = col * value * (string * table) option
(** A written column, its value, and when the column is a foreign key into a tenant or owned table (a [ref] column,
    an owned via, any other snapshot FK into such a table): (the parent's key column, the classified parent), so the
    printer writes its ref check without resolving a name. *)

type stmt =
  | Select of { distinct : bool; src : source; items : item list; where : pred option; order : (dir * col) list; limit : int32 option }
      (** [limit] meets no column: 1 .. 2147483647; an [E_int] item: 0 .. 2147483647 *)
  | Count of { src : source; where : pred option }
  | Insert of { alias : string; target : table; values : written list; returning : col option }
  | Insert_select of { alias : string; target : table; values : written list; src : source; where : pred option }
  | Update of { alias : string; target : table; set : written list; where : pred option; own_row : bool }
  | Delete of { alias : string; target : table; where : pred option; own_row : bool }
  | Steps of { guard : pred option; steps : (string option * stmt) list }
      (** A step's name mapped ("new_group"). The steps rule counts the reads the form writes (from, join,
          exists, where, an update or delete target); the reads the printer adds (an owned occurrence's [exists] into
          its parent, a ref check) are not counted: the builder never writes an owner, via or login column, so the
          ownership those reads decide cannot change between steps, and G1/G2 (spec 03) hold whatever order they
          see. An insert's ref check against a table an earlier step updates or deletes is refused
          ([sql/build-write]): the text checker, the second check, cannot carry that check past such a write. *)

(** {1 The principal side} The policy's principal clauses, with the snapshot's spellings and column types (the
    printer's input; no name is resolved after validation). *)

type plogin = {
  ltable : string;
  lkey : string;  (** the principal column *)
  lkey_ty : nty;
  lmatch : (string * string * nty) list;  (** column, placeholder without [@], column type *)
  lreq : (string * int32) list;  (** column, a non-negative decimal value *)
}

type pside = {
  login : plogin option;
  staff : (string * string * nty) list;  (** the staff clause's matches: column of the login table, placeholder, type; [] none *)
  minted : string option;  (** the principal clause's placeholder without [@] *)
  key : nty option;  (** the principal key's type: the login principal column's, else the owner columns' *)
}

(** {1 The form} *)

type form
type checked

val is_form : Sexp.t -> bool

val parse : ?top:bool -> Sexp.t -> (form, Diag.t list) result
(** [sql/build-shape] (a clause outside the grammar), [sql/build-duplicate] (two queries of one name). [~top:false]:
    the form is not at the top level of its file, refused ("sql-queries is a top-level form"). *)

val policy_ref : form -> string * string * Loc.span * int list
(** (import module, policy name, the POLICY atom's site): [Notes-db.notes] is ("Notes-db", "notes", ..). *)

val principal_module : form -> string option

val principal_site : form -> (string * (Loc.span * int list)) option
(** The [(principal M)] clause's module and site. *)

val parse_errors : form -> Diag.t list
(** The refusals of the form's queries that did not parse, and of repeated query names: the
    form parses when its policy and principal clauses do; {!validate} reports these with the others' refusals. *)

val duplicate_principal : string -> first:Loc.span * int list -> Loc.span * int list -> Diag.t
(** [sql/build-duplicate] at the second [(principal M)] clause of one module name across the forms of a file: each form writes the module [M]. *)

val query_names : form -> (string * (Loc.span * int list)) list
(** Each [(query NAME ..)]'s name and site, in order. *)

val top_level_only : Sexp.t -> Diag.t
(** [sql/build-shape] "sql-queries is a top-level form: ..": the form in a module, in macro output or in an
    expression. *)

val duplicate_query : string -> first:Loc.span * int list -> Loc.span * int list -> Diag.t
(** [sql/build-duplicate] at the second [(query NAME ..)] of a name, in one form or across the forms of a file. *)

type loaded
(** A policy item whose snapshot loaded and passed [Sql_policy_item.validate]: the only input {!validate} takes, so no
    query is validated against an unchecked policy. *)

val load : form -> Sql_policy_item.t -> (loaded, Diag.t list) result
(** The policy's snapshot through [Sql_policy_item.load] and [validate]; any diagnostic is [sql/build-policy] at the
    POLICY atom ("policy notes does not load: .."), fail closed. *)

val loaded_policy : loaded -> Sql_policy_item.t
val loaded_schema : loaded -> Sql_schema.t

val login_protected : loaded -> (string * string list) option
(** The login table and every column of it a built write never sets (principal, match, require and the staff clause's
    match columns), lowercased: the set [assigns] refuses. *)

val validate : loaded -> form -> (checked list, Diag.t list) result
(** Every query of the form, in order; [Error] holds every query's first refusal. Every name the printer may emit
    (owner, via and parent key columns, owned-chain parents, the login table and its columns, foreign keys of ref
    checks) passes the printed-name rule before [Ok]. No exception escapes [parse], [load] or [validate]: an
    unexpected one is [internal/ice] naming the query. *)

val name : checked -> string
(** "notebook-rename" *)

val module_name : checked -> string
(** "Notebook-rename" *)

val span : checked -> Loc.span * int list
(** the (query ..) form *)

val stmt : checked -> stmt

val params : checked -> (string * string * nty) list
(** (nl name, placeholder without [@], type), in order of first use. *)

val principal : checked -> pside option
(** None: the form has no [(principal ..)] (a tenant-free policy) *)

val row : checked -> (string * nty) list
(** The row's fields of a [select] (item names) or [count] (["n"]); [] for a write. *)

val lint_allows : checked -> (string * string) list
val heads : (string * string) list
(** the form and its clause heads with their usage *)

(* [fix] replaces the code's one hint text when that text would not say how to fix this refusal *)
val diag : ?fix:string -> string -> Loc.span * int list -> string -> Diag.t
(** [diag "policy" site msg]: the [sql/build-policy] diagnostic at [site], its message ["sql-queries: " ^ msg] and its
    code's fix title; the expander's own refusals are made here, never copied. *)

val where_ : Loc.span * int list -> string
(** "LINE:COL" of a site, as the duplicate diagnostics name the first definition *)
