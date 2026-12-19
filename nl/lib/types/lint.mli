(** The lints of 10 §4: the declaration lints ([lint/bool-pair], [lint/unrefined-int] and the rest
    of {!decl_lints}), the expression lints ({!expr_lints}), and the [(lint-allow NAME "reason")]
    attribute that suppresses them (on a declaration, or on a record field). *)

(** [run ~strict ?site ?call_span ?typed f]: the lint warnings over the typed file, by position. Type
    declarations (record fields, variant payloads) are always linted; fn params, vals and sig vals only
    when [strict]. The expression lints ({!expr_lints}) run over {!roots} only when [typed] (default
    true: the file has no error); their default-on ones are reported without [strict]. [site] is the
    file's expansion site (derived fns are not roots), [call_span] the source span of a macro call by
    its path (a node of template text is not linted); both default to "no expansion". *)
val run :
  strict:bool ->
  ?site:(int list -> (string * int list) option) ->
  ?call_span:(int list -> Loc.span option) ->
  ?typed:bool ->
  Tast.file ->
  Diag.t list

(** The names [lint/unrefined-int] treats as quantities. *)
val vocabulary : string list

(** [name_matches n]: [n], lower-cased, equals a vocabulary word, ends with [_word] or starts with
    [word_]; never a bare string suffix, never a camelCase boundary. *)
val name_matches : string -> bool

(** [lint/float-money]'s vocabulary under {!name_matches}'s rule (nl sql-gen's [sql/float-column] reuses it). *)
val money_name_matches : string -> bool

(** [lint/float-time]'s 21 words, matched by {!name_matches}'s rule: a bare
    [float] or [int] field (default on) or parameter ([--strict]) so named; where it fires,
    [lint/unrefined-int] is skipped for that name. *)
val time_vocabulary : string list

(** [lint/ambient-clock]'s OCaml targets: a user [.nli] val bound to one (its
    shim, else the import path and its name with [-] read as [_]) without [(effect ambient)] is
    reported at the item, default on and not suppressible. *)
val ambient_clocks : string list

(** The lint-relevant declarations of an untyped file, with their [(lint-allow ..)] attributes. *)
val decls : Ast.top list -> Tast.lint_decl list

(** The number of [(lint-allow ..)] attributes (declaration or field level) of the typed file that
    suppress a lint; an allow where its lint would not fire is not counted. The count does not depend
    on [--strict]. [run] and [allow_count] share one analysis: the last file analysed (physical
    identity) with the same [typed]; [site] and [call_span] are assumed the same for one file. *)
val allow_count :
  ?site:(int list -> (string * int list) option) -> ?call_span:(int list -> Loc.span option) -> Tast.file -> int

(** {2 The expression lint pass} *)

(** The declaration whose [(lint-allow ..)] attributes suppress a lint in a root: the enclosing [fn]
    or [val] ([cname]: module path @ name; [callows]: (declaration path, allows)); empty for a test
    or property body. *)
type carrier = { ckind : string; cname : string list; callows : (int list * (string * string) list) list }

(** What an expression lint sees at a node: the file, the root's carrier, whether the root is a
    test/property body, the definition of a type path (local, imported, prelude), the template
    test, [fire ~default_on ~node lint mk] (reports [mk ()] unless [node], the node the
    lint matched, is macro template text or the carrier allows [lint]; [default_on]: reported
    without [--strict]) and [once lint e] (true the first time [lint] asks about the node [e], by
    path and span, within the root), and [locks], the file's lock bodies ({!Lock_walk.bodies},
    computed once per analysis), the carrier holding each lock call, and the inner lock calls
    lint/nested-lock has reported;
    [memo], the file's {!memo}, and [uses_dur_conv];
    [fire ~also] also honours the allows [also] (another carrier's). *)
type ctx = {
  file : Tast.file;
  carrier : carrier;
  in_test : bool;
  decl_of : Ty.path -> Ast.tydef option;
  is_template : Tast.expr -> bool;
  fire : ?also:(int list * (string * string) list) list -> default_on:bool -> node:Tast.expr -> string -> (unit -> Diag.t) -> unit;
  once : string -> Tast.expr -> bool;
  locks : locks Lazy.t;
  memo : memo;
  uses_dur_conv : bool Lazy.t;  (** the root applies [Duration.to-ms] or [Duration.to-seconds], or names a val of [memo.dur_vals] *)
}

(** Per-file facts computed once per analysis and shared by every root's [ctx]: the top-level val
    and fn tables by path (the fns' bodies and the fns themselves), and the top-level vals whose body applies [Duration.to-ms] or
    [Duration.to-seconds]. *)
and memo = {
  top_vals : (string list * Tast.expr) list Lazy.t;
  top_fns : (string list * Tast.expr) list Lazy.t;
  top_sigs : (string list * Tast.fn) list Lazy.t;  (** the same-file fns by path (lint/consume-once reads their schemes and attributes) *)
  dur_vals : (string list * Tast.expr) list Lazy.t;
}

and locks = {
  bodies : Lock_walk.body list;
  level : Tast.expr -> int option;  (** the declared lock levels, {!Lock_walk.levels} *)
  holder : (int list * int * int, carrier) Hashtbl.t;
  nested_seen : (int list * int * int, unit) Hashtbl.t;
}

(** The declaration lints and the per-root lints (unbounded-global-table, nested-lock,
    split-critical-section, flight-reentrant, consume-once) fired by name; with {!expr_lints}, the names of [Expand.lint_names]. *)
val decl_lints : string list

(** Each expression lint, by name (as in [lint-allow]), run on every node of every root (pre-order,
    {!Infer.iter_expr}); template nodes are dropped at [fire] (by its [node]), not before. A lint exempt in tests checks [ctx.in_test] itself. *)
val expr_lints : (string * (ctx -> Tast.expr -> unit)) list

(** the shims (by [ml_name]) whose use in a test-io, directly or through same-file fns up to 3
    deep, is [lint/connect-in-test] (default on, not suppressible, so in neither list above). *)
val connect_targets : string list

(** what a [Var] denotes at a site: [Body] a let- or pattern-bound name's expression (a
    match-bound name: its scrutinee), [Top_val] a top-level val's body, [Opaque_local] a parameter (varies per
    call), [Nonlocal] a prelude value or top-level fn. *)
type origin =
  | Body of Tast.expr * (Tast.expr -> origin)
  | Top_val of Tast.expr * (Tast.expr -> origin)
  | Opaque_local
  | Nonlocal
(** a [Body] or [Top_val] carries the resolver of the scope its binding was made in *)

(** [scope_of ctx e] resolves the Vars at node [e] by the bindings in scope there (shadowing respected). *)
val scope_of : ctx -> Tast.expr -> Tast.expr -> origin

(** [constant_expr e]: a literal, a constructor of constants, a tuple or list of constants, a pure prelude fn or a top-level fn applied to constants (never a state creator or a deref), or a Var that
    [resolve] (default: every local is [Opaque_local], everything else [Nonlocal], so none is constant) traces
    within 3 links to one. Exhaustion is not constant. *)
val constant_expr : ?resolve:(Tast.expr -> origin) -> Tast.expr -> bool

(** [mentions_local e]: [e] mentions an [Opaque_local], a [Body] that does, or a [Top_val] whose body is not
    constant. A chain longer than 3 links is unknown and counts as not local (silent). *)
val mentions_local : ?resolve:(Tast.expr -> origin) -> Tast.expr -> bool

(** The roots: fn bodies and their requires/ensures (modules and functors included; fns a
    [(derive ..)] generated excluded by [site], vals likewise), top-level and module-level vals, and test, test-io
    and property bodies flagged [true]. Measures and invariants are not roots. Source order. *)
val roots : ?site:(int list -> (string * int list) option) -> Tast.file -> (carrier * Tast.expr * bool) list

(** A dotted .nli item name under the module path [modpath]: (its module path, its last component). *)
val split_item : string list -> string -> string list * string

(** The type definitions of the file, its imports and the prelude, by type path. *)
val decl_of : Tast.file -> Ty.path -> Ast.tydef option

(** [growing_container ~decl_of t]: [lint/unbounded-global-table]'s predicate: [t] is
    a container that grows with its input ([Hashtbl.t], [Buffer.t], a ref to a list), reached through
    [mutex], [atomic], [ref], tuples, a user record (expanded one level) and aliases ([decl_of], at most
    8 deep). The prelude's opaque bounded types have no definition, so none counts. [nl scope] reads it
    for [state.vals]. *)
val growing_container : decl_of:(Ty.path -> Ast.tydef option) -> Ty.t -> bool

(** The nl name of the value a [Var] node denotes ([Int.of-string?], [M.t-of-yojson]); [None] for a
    local or any other node. *)
val nl_name : Tast.expr -> string option

(** the parse family's fixed members; {!in_parse_family} adds [Decimal.parse-*?] and the
    [*-of-yojson]/[*-of-sexp]/[*-of-req-json] hooks. *)
val parse_family : string list

val in_parse_family : string -> bool

(** [lint/secret-literal]'s anchored token prefixes, each needing a run of token characters
    [A-Za-z0-9_-] after it (8; [AKIA] 16 of [A-Z0-9], [AIza] 35, [SG.] 22 then [.]); the PEM
    substring [secret_begin]; the case-insensitive [secret_assignments], each needing 8 value
    characters after it (the value ends at whitespace, & ; , a quote or an apostrophe); [secret_substrings] is
    [secret_begin :: secret_assignments]. *)
val secret_prefixes : string list

val secret_begin : string
val secret_assignments : string list
val secret_substrings : string list
val looks_like_secret : string -> bool
