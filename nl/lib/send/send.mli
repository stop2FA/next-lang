(** The send pass (spec 07 §2.3, §5.2, §6, §9, §13, §15): phase [send], run by
    [Driver.analyse] on every file that typed. It reads [Tast] and never rewrites it, so emission does
    not depend on it.

    {b Site 1} ([(sendable a)] at an instantiation), keyed on the callee's Mty ([Mode.scheme]), not on
    its identity: every occurrence of a top-level, sig or .nli value whose scheme flags a variable, of
    a let-alias of one (Mode keeps the aliased scheme), and every application of any callee whose Mty
    flags a variable (a parameter of a written demand-carrying type included). At a saturated or
    partial call each flagged variable is bound from the arguments' [Mode.mty] ([Mty.bind] against
    the written parameters, joined), else from [Mty.plain] of the occurrence type; the instance is
    graded by [Grade.of_mty] with the scope's [inside]/[rigid] (a variable left free by inference is
    sendable). A local instance is [send/not-sendable-type], or [send/lock-escape] when the callee is
    [Mutex.with_lock]/[swap_lock] (by [Var.nli] identity, which only picks the message) and the
    variable is its result [r]. Bindings with no join are [send/mode-mismatch] at the call ("the
    arguments instantiate `a` with incompatible modes") and that variable is not graded. 07 §9: an
    argument that is directly an [Unsafe] node contributes no bindings; the other arguments' bindings
    are still graded, and a variable bound only by such arguments is waived.

    {b The flow check} (site 2). At every flow point
    of 06 §7.4 the value's [Mode.mty] must be [Mty.sub ~variance] the target's Mty:
    - call argument: the callee's [Mode.scheme] instantiated at the occurrence type (written demands
      and modes kept; a type variable is [Mty.plain] of its instance, so a polymorphic or inferred
      position carries no demand), except that a variable an argument binds at an INVARIANT position
      (a cell's contents) takes that argument's binding: a write must meet what the cell holds;
    - fn result: the body against [Mty.of_written rret] (site 5: a [(sendable (-> ..))] result needs
      a sendable body), and a val's body against its written type;
    - record field init, record [Update] and [set!] of a mutable field: the field's written type at
      the record's type arguments; constructor arguments: the payload's written type likewise;
      [option]/list/tuple components and a [ref] cell: the component of the target. A literal in no
      other flow is a flow into its own (inferred) type;
    - [set!] of a [ref]: the cell's contents as [Mode.mty] of the ref gives them;
    - [(: e T)]: [e] (its Mty before the assumption) against [Mty.of_written T]; then, for
      [(sendable ..)], [e] is assumed (Mode gives it the written Mty), and any flow into [e] compares
      that;
    - [parallel] branch: its result against [Mty.plain] of its type.
    A target is pushed to the value through [if]/[match]/[let]/[do] results and literal components; a
    lambda literal at an arrow target is checked by its captures when the target is [Sendable]
    ([send/unsendable-capture], one [unsafe_sites] entry per capture) and its body against the
    target's result. Any other value is compared by [Mty.sub]: a [`Demand] failure is
    [send/mode-mismatch] ("`(Par.spawn pool)` requires a sendable argument; this position would lose
    that requirement", the value text cut so the message fits 160 bytes; the target's Mty in
    [expected], the value's in [actual]; the fix "annotate the parameter `(sendable (-> ..))` or
    apply it directly", the position's kind substituted, a hint (fix shape h, 10 §4)); a [`Mode]
    failure is [send/local-arrow] (a named top-level function by [Mode.chain], one secondary per
    link; a sendable value at an invariant position the target describes as local has its own
    message). Mode keeps [(sendable a)] flags through instantiation ([Mty.subst_keep]); a flow keeps
    them on the value side only at variables a let binding generalises ([Mode.let_rigid]), where the
    binding's inferred scheme cannot carry them, so a target without the flag fails [`Var]:
    [send/mode-mismatch] ("requires a sendable type argument"), and site 1 skips that occurrence. Any
    other [`Var] failure is [send/not-sendable-type]. An [Unsafe] value is not checked (07 §9).

    {b Site 1 and flags carried by data}: a bare occurrence instantiated at a variable
    its let binding generalises is not graded there; the flag travels in the Mty (tuple, record,
    constructor, list, pattern binders by projection) and every instance is graded where the binding
    is used: a local binder's occurrence or application whose Mty flags a variable, and a field access
    (applied or not), whose scheme is the field's written Mty with every unflagged parameter at the
    receiver's argument (so a concrete receiver [(maker (ref int))] is graded too).

    {b Site 4}: every written type of a fn parameter or result, val, record field, constructor
    argument, alias, sig val and annotation ([Tast.file.annots]): [(atomic T)], [(domain_local T)],
    [(Par.promise T)] and [(sendable T)] whose [T] is local with every type variable sendable (a
    closed local [T]) are [send/not-sendable-type] at the written type's node (its span from
    [?forms], the expanded source; else the enclosing form's), once per node; with a type variable
    they are well-formed. An alias is checked where it is declared, not where it is used. A sig val's
    type mentioning a type the signature declares is not checked (sig scope).

    {b Site 3}: each [parallel] form. Each branch is the body of a sendable thunk: one
    [send/unsendable-capture] per form naming every offending branch; each branch result
    type must be sendable ([send/not-sendable-type]).

    {b Site 6} (07 §2.3, §5; [send/sig-grade]): every module's and functor's own signature and the
    file signature, against the body; and at each functor application [(module N (F A))], the
    argument [A] as its clients see it (its own signature's declared grades and Mtys when sealed)
    against the parameter's signature, reported at the application. A functor body trusts its
    parameter's declarations (Mode), so every argument is checked: a direct module
    by its own signature when sealed (a plain arrow there is local: "A's signature declares `g :
    (-> int int)`, a plain arrow, which is local", secondary at the item), else its
    implementation; an applied functor [(module N (F A))] by F's result signature, else by F's
    body implementation; an argument whose values cannot be reached is "the argument's signature
    is unknown" when the parameter requires anything. Signature types are requalified to the
    module's paths ([Mty.requalify]). A [(type t sendable)] /
    [(type (box a) sendable)] whose [Grade.tsig] is [Tlocal] names the culprit at its written
    field or constructor: a mutable field first, then the first component whose grade is local
    (preferring one that mentions no type of the file, whose grade may be local only through the
    culprit); an argument's type sealed abstract without [sendable] is [G-Sig]. A sig val: the
    implementation's Mty ([Mode.impl_mty]) against [Mty.of_written] of the declaration: a
    [(sendable a)] the implementation flags is bound against the declaration and must stay flagged
    or be instantiated with a sendable type; then [Mty.sub] (a plain sig arrow is local, so any
    mode conforms; a declared [(sendable (-> ..))] over a local implementation prints
    [Mode.chain], one secondary per link; a parameter demand the declaration lacks is reported).

    {b [send/forbidden-import]} (07 §6): an imported [.nli] item whose [(shim "..")] or implied
    OCaml path, canonicalised ([Lib__M] is [Lib.M], a leading [Stdlib.] is dropped), lies in
    [Domain], [Domainslib], [Thread], [Nl_rt], [Nl_rt_eio], [Eio.Domain_manager] or
    [Eio.Executor_pool] ([Nli.forbidden_ocaml_path]), at the item in the [.nli] file; the message
    names the canonical path. The prelude is not an import, so it keeps shimming [Nl_rt]. The import
    form itself is reported by [Infer_top] before the [.nli] is read, and [(require ..)] by
    [Driver]; all three are phase [send].

    {b [send/par-in-fiber]} (07 §7, a warning): each [parallel] form and [Par.*] call ([Par.Dls]
    excepted: it does not block) lexically inside a lambda written directly as an argument of
    [Eio.Fiber.both], [Eio.Fiber.fork], [Eio.Fiber.map] or [Eio.Clock.with-timeout?], or inside the
    list literal of [Eio.Fiber.all] (by [Var.nli] identity); named functions are not followed.

    Each [Mode.conflicts] entry is also [send/mode-mismatch] (once per path and message, with site
    1's). Mode records a conflict where a moded type is computed: at every site and flow point above
    (so at every call argument, literal component and fn or val result), and wherever a group mode
    needs one. A moded type is not computed for an expression that is not a flow point (a let
    initialiser, a statement), so an arity disagreement there that never flows anywhere is not a
    send error. Site 1 computes the arguments' bindings itself, so a call in statement position is
    covered. *)

val check_file : ?deny_unsafe:bool -> ?forms:Sexp.t list -> Tast.file -> Diag.t list
(** Sorted by [Diag.sort]. [?deny_unsafe] ([--deny-unsafe], 07 §9): each [unsafe_sendable] site is
    also [send/unsafe-denied] ("unsafe_sendable is denied by --deny-unsafe"), at the site. [?forms]:
    the expanded top-level forms the file was parsed from (Driver passes them), for written types'
    spans. *)

val trust : Tast.file -> int * int
(** The send pass's trust surface (07 §9; 10 §2): the number of [unsafe_sendable] sites (the
    [Unsafe] nodes of every fn, measure, val, test and property body and contract, module and
    functor bodies included), and the number of audited items: every [sendable (audit ..)] type and
    val of every imported user [.nli], used or not (an import is the trust decision). The prelude's
    pre-audited items count 0 (they are never imported). *)

type audit_entry = {
  kind : [ `Unsafe | `Audit ];
  span : Loc.span;  (* the site, or the item's form in its .nli file *)
  path : int list;
  ty : string;  (* the site's type ([Ty.to_string]); an item's text, [(val Z.of_int : (-> int t))], [(type Z.t opaque)] *)
  reason : string;  (* the unsafe_sendable reason, or the audit string *)
}

val audit_entries : Tast.file -> audit_entry list
(** [nl audit --parallel]: every site and audited item {!trust} counts, sorted by file (bytewise)
    then offset. An item's name is qualified by the module it is imported as. *)
