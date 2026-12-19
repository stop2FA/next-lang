(** The [(sql-policy NAME clause+)] item of a user [.nli] file: read and shape-checked
    here, imported like any [.nli], emitting nothing. Only [(dialect mssql)] is supported; [transitions] and
    [invariant] are [sql/policy-shape] ("not supported"). SQL names and placeholders are string literals. *)

type lit = Int of int | Str of string

type term = Param of string  (** ["@x"], lowercased *) | Lit of lit

type pred =
  | And of pred list
  | Or of pred list
  | Not of pred
  | Cmp of string * term * term  (** = <> < <= > >= *)
  | Is_null of term
  | Owns of string * term
  | Principal of term
  | Staff

type clause_node =
  | Dialect
  | Schema of string
  | Login of { table : string; principal : string; matches : (string * string) list; requires : (string * lit) list }
  | Staff_clause of { matches : (string * string) list; param : string; ty : string }
  | Principal_param of { param : string; ty : string }
  | Tenant of string * string
  | Owned of string * (string * string) list
  | Same_tenant of string
  | Link of string  (* an owned link table: a delete needs any one via, every insert or via update same-tenant *)
  | Reads of [ `Checked | `Unchecked ]
  | Global_read of { table : string; columns : string list; reason : string }
  | Global of { table : string; reason : string }  (* a table no principal owns, counted *)
  | Ref of { table : string; column : string; target : string }  (* a written FK value NULL or the key of an owned TARGET row *)
  | Procedure of proc  (* [body] None: a trusted declaration *)
  | Writes of { query : string; sets : (string * string list) list }
  | Writes_declared_all

and proc = {
  pname : string;
  body : string option;
  params : string list option;  (* the formals in order, "@name"; None: the body's *)
  outputs : string list;  (* the formals the procedure may assign through an output argument *)
  preads : string list;
  pwrites : string list;
  requires : pred option;
}

type clause = { c : clause_node; cspan : Loc.span; cpath : int list }

type t = { name : string; schema : string; clauses : clause list; span : Loc.span; path : int list }
(** The dialect is [mssql] (the only one supported). *)

val is_policy : Sexp.t -> bool
val parse : Sexp.t -> (t, Diag.t) result

val type_names : t -> (string * clause) list
(** The written TYPE of every [staff]/[principal] clause, with its clause (resolved in the importer). *)

val match_cols : t -> (string * string list) option
(** The login table and its match columns (lowercased): those the login clause and the staff clause compare with a
    param. The text checker refuses a write naming one wherever it is reachable; the builder refuses
    setting one: one function, so the two sets cannot drift. *)

val heads : (string * string) list
(** The clause heads and their usage, for the full vocabulary page. *)

val duplicates : t list -> Diag.t list
(** [sql/policy-duplicate] at every policy after the first (one dialect: mssql). *)

val load : t -> (Sql_schema.t, Diag.t) result
(** Reads the [(schema FILE)] snapshot ([schema] is resolved against the [.nli]'s directory by [Nli.policies]); a
    missing or malformed file is [sql/policy-shape] at the policy (fail closed). *)

val validate : t -> Sql_schema.t -> Diag.t list
(** [sql/policy-shape] at every clause naming a table, column or FK the snapshot lacks, and at an [owned] clause
    whose referenced table has no primary key. *)

val unchecked_refs : t -> Sql_schema.t -> (string * string * string) list
(** (table, FK column(s), target) of every snapshot FK into a tenant table no clause checks. *)
