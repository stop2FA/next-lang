(** The trust surface of a typed file (spec 06 §5, §8; 07 §9; 10 §2): the [(assume p)] sites, counted in
    the summary's [trust] object and denied under [--deny-assume], with the send pass's counts. *)

val assumes : Tast.file -> (Loc.span * int list) list
(** Every [Assume] node of the file's fn, measure, val, test and property bodies and contracts,
    module and functor bodies included, in source order: its span and path. *)

val nli_uses : Tast.file -> (string * Loc.span * int list) list
(** The distinct refined [.nli] items ({!Boundary.refined}) the file's code uses, each with its
    first use (span and path) in source order: every use of such a value is a call through its
    trusted signature ({!Vc}) or a reference whose type is that signature, and a call to a checked
    boundary is instrumented under [--runtime-checks] ({!Boundary}). Qualified nl names
    ([Array.get!]), in order of first use. *)

val nli_pure_uses : Tast.file -> (string * Env.value_info * Loc.span * int list) list
(** The distinct unrefined user [.nli] items marked [(pure)] that lemma-reachable code calls or
    passes on ({!Total.lemma_nli_uses}; 06 §5): dotted name, the item, first use (span and path),
    in source order. Their totality and purity are trusted; [nl audit --refine] lists them. *)

val nli_refined : Tast.file -> int
(** [List.length (nli_uses f)]. *)

val paid : Tast.file -> int
(** The [(paid n)] items of the file's imported user [.nli] files: [Diag.trust.paid]. *)

val catch_items : Tast.file -> (string * string * Nli.catch_kind) list
(** The items of the file's imported user [.nli] files carrying any [(catch ..)] kind (typed row,
    [(catch)], [(catch string)]), used or not, once per import, in import
    then item order: the [.nli] file (the item's span, lexically normalised as [nl scope] keys it,
    {!Source.lexical}), the item's name, its kind. [nl audit --catch] lists them. *)

val nli_catch : Tast.file -> int
(** [List.length (catch_items f)]: [Diag.trust.nli_catch]. *)

val sql_items : Tast.file -> (string * Loc.span * string) list
(** (kind, site, text) of each policy escape: [unchecked] (an (sql-unchecked ..) val); [global-read],
    [link], [procedure], [global], [reads-unchecked] and [fk-unchecked] (an imported policy's clauses);
    each [mint-constant], a nullary (or unit-only) producer of a policy TYPE in its mint module's signature;
    and [ocaml-sql] and [ocaml-poly] (a val of an imported .nli whose type reaches a query, connection, pool or
    policy TYPE, or quantifies a type variable). [Diag.trust.sql_unchecked] is its length. *)

val sql_listed : Tast.file -> (string * Loc.span * string) list
(** What [nl audit --sql] lists: {!sql_items}, then each [mint-deploy] producer (a policy TYPE made from [Eio.env]),
    listed and not counted. *)

val sql_sites :
  site:(int list -> (string * int list) option) -> Tast.file -> (Loc.span * int list) list * (Loc.span * int list) list
(** The literals [Sql_policy.covered] counts ({!Sql_policy.covered_sites}): those
    written by hand (their node is no output of [sql-queries] by [site]), then those built. *)

val sql_hand_verdicts :
  site:(int list -> (string * int list) option) -> Tast.file -> Diag.t list -> (Loc.span * int list * string list) list
(** Each hand site of {!sql_sites} not escaped by [(sql-unchecked access ..)], with the codes of the
    [sql/*] errors at the literal or at another argument of its constructor, sorted and distinct; [[]] when it
    proved (read after a decided policy phase). *)

val sql_hand_proved : site:(int list -> (string * int list) option) -> Tast.file -> Diag.t list -> (Loc.span * int list) list
(** The hand sites of {!sql_sites} the text checker proved, read from the file's diagnostics after a decided policy
    phase (z3 run): not escaped by [(sql-unchecked access ..)], no [sql/*] error at the literal or at another argument
    of its constructor. [Diag.trust.sql_hand] is its length; [nl audit --sql] lists each as [hand-text]. *)

val nli_lemma_uses : Tast.file -> (string * string * string * Loc.span * int list) list
(** Every call of a bodiless [.nli] lemma (06 §5): OCaml name, lemma name, [.nli] file as written,
    the use's span and path, in source order. *)

val nli_lemmas : Tast.file -> (string * string * string * Loc.span * int list) list
(** {!nli_lemma_uses}, each lemma once at its first use: the assumptions [assumed] counts (not part
    of {!nli_uses}). *)

val provenance_sites : Tast.file -> (string * Loc.span * int list * string * string option) list
(** Every call site of [Req.unchecked] (kind ["unchecked"]), [Html.raw] (["raw"]), [Secret.reveal]
    (["reveal"]), [Https.origin-of-config?] (["origin_of_config"]), [Https.get-url?] (["get_url"]) and the
    first use of each distinct imported [.nli] item whose shape needed [(audit "..")] ([Nli.Provenance]),
    [sendable] or not (["nli"], with its audit reason), in source order: kind, span, path, item name,
    reason. [Diag.trust.provenance] is its length. *)

val count :
  ?site:(int list -> (string * int list) option) -> ?call_span:(int list -> Loc.span option) -> core:Ast.top list -> Tast.file -> Diag.trust
(** [assumed] = [List.length (assumes f) + List.length (nli_lemmas f)], [nli_refined], [partial] = the
    [(partial ..)] fns of the core ({!Total.partials}); [unsafe_sendable] and [audited] from {!Send.trust}
    (07 §9); [lint_allowed] from [Lint.allow_count]; [provenance] = the length of {!provenance_sites};
    [paid] = {!paid}; [nli_catch] = {!nli_catch}; [sql_unchecked] = the length of {!sql_items}. The
    [sql_skipped], [sql_hand] and [sql_built_unproved] counts are 0 here. *)

val deny : Tast.file -> Diag.t list
(** [--deny-assume] (06 §5): one [refine/assume-denied] error at each {!assumes} site and at each
    call of a bodiless [.nli] lemma ("lemma `l` is assumed from `M.nli`"). *)

val nodes : Tast.file -> Tast.expr list
(** Every expression node of the file's fn, measure, val, test and property bodies and contracts,
    module and functor bodies included, pre-order, top-level items in source order (a fn's contracts
    after its body; the walker {!assumes},
    {!provenance_sites} and [nl scope] count over). *)
