(** The [(sql-queries ..)] expander's file-aware half: the
    policy the form names, resolved from the file's own [(import ..)] tops exactly as the type checker resolves an
    import ([Nli.import_path], [Source.read], [Nli.policies]), then loaded ([Sql_build.load]). Fail closed: any
    failure is [sql/build-policy] at the POLICY atom and no query is built. *)

val resolve : file:string -> Sexp.top list -> Sql_build.form -> (Sql_build.loaded, Diag.t list) result
(** The loaded policy, or [sql/build-policy] when: no top-level [(import MOD (ocaml "F.nli"))] names the
    policy's module; the [.nli] cannot be read ([cannot read F: ..], as the type checker words it); the
    [.nli] has no policy item of that name (a malformed item of that name: its own diagnostics, at the
    item in the [.nli], then [sql/build-policy]); or [Sql_build.load] fails (the snapshot and
    [Sql_policy_item.validate]). *)

val expand :
  file:string -> tops:Sexp.top list -> seen:(string * (Loc.span * int list)) list -> Sexp.t ->
  (int list * Sexp.t list) list * Diag.t list * (string * (Loc.span * int list)) list
(** Per [(query ..)] path (source coordinates), its items, in order, preceded by the [(principal MOD)] clause's path
    and the principal module when the form has one; the diagnostics; the form's query names and
    sites (the caller adds them to [seen] for the file's later forms). Per query one module
    [Name] holding its [params] record, its row type and decoder in a nested module [Row] ([derive sql-row], expanded
    by the caller; a row field may share a param's name), per
    principal case an input record, encoder, sqltype list and literal [val] (texts, placeholder order and types only
    from [Sql_print_tsql.print]), and the runner [fetch] (select, count) or [run] (update and delete through
    [Mssql.exec-count]; a batch through [Mssql.exec], its counts summed without [(returning ..)]). A tree the
    printer refuses ([Sql_build_tree.Internal]), a generation failure or an empty expansion is [internal/ice] at the
    [(query ..)] form, and that query yields nothing. Any refusal of the form yields [[]] and the
    diagnostics. A query name already in [seen] (an earlier form of the file) is [sql/build-duplicate] at this form's
    query, and nothing of the form is built; so is a [(principal M)] whose module an earlier form
    writes, at this form's clause, and a staff or minted TYPE whose module the file defines only below the
    form is one [sql/build-policy] at the form. The caller ([Expand]) sets the origin
    [("sql-queries", path)] and the paths of the items (no [Expand] call from here: module cycle). *)

val reclassify : ?explained:int list -> Sexp.top list -> expanded:Sexp.t list -> Diag.t list -> Diag.t list
(** an Error of phase [sql] other than [sql/policy-write-set] at a node the
    form wrote (origin [("sql-queries", path)]) is [internal/ice] at the [(query ..)] form: [sql-queries query NAME
    (CASE): the second check refused the built text: CODE: MESSAGE] (at most 160 bytes), the original kept as a
    secondary note. Every other diagnostic is returned unchanged. [tops]: the source file; [expanded]: the expanded
    forms the diagnostics' paths name. [explained]: the top indices of forms whose staff/principal TYPE
    premise the driver reported at the clause; their [sql/policy-principal-type] copies are dropped. *)

val once_per_query : Diag.t list -> Diag.t list
(** Keeps the first of the diagnostics at one query's nodes with one code, severity and message (the
    copies its principal cases share, [lint/unused-allow] of a copied [(lint-allow ..)] among them); the
    rest are unchanged, in order. *)

(** Fault injection, only for the tests that make the second check (the policy check of a built text)
    refuse it: a test sets a hook and restores it. *)
module For_tests : sig
  val tree : (Sql_build_tree.query -> Sql_build_tree.query) ref
  val printed : (Sql_print_tsql.printed -> Sql_print_tsql.printed) ref
  val items : (Sexp.t list -> Sexp.t list) ref
end

(** a built query of a file, as [nl audit --sql] and [nl expand --sql-texts] see it *)
type built = {
  at : Loc.span * int list;  (** its [(query ..)] form *)
  policy : string;
  name : string;
  query : Sql_build_tree.query;
  printed : Sql_print_tsql.printed list;  (** the texts the expansion writes, in case order *)
}

val built_queries : file:string -> Sexp.top list -> built list
(** every [(query ..)] of the file's top-level [(sql-queries ..)] forms that resolves, validates, lowers and prints, in
    source order; a form or query that does not yields nothing here (its diagnostics are the expansion's) *)

val case_file : Sql_build_tree.principal -> string
(** the case as the literal's val names it: [login], [staff], [minted], [none] ([by-CASE], [NAME.CASE.sql]) *)

val case_scope : Sql_build_tree.principal -> string
(** the case as [nl scope] and [nl audit --sql] name it: [login], [staff-as], [minted], [none] *)

val summary : built -> string
(** [nl audit --sql]'s text of a built query: [built POLICY NAME: KIND TABLE (CASES)], e.g. [built notes notebook-rename:
    update notebooks (login, staff-as)]; a batch of several steps [steps KIND TABLE, ..] *)
