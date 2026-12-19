(** The refinement checker's driver (spec 06 §9, §10): {!Vc} per top-level function, {!Solver} per
    obligation, and the [refine/*] diagnostics.

    {b Diagnostics.} A refuted obligation ([sat]) is reported with the obligation's code
    ([refine/precondition|postcondition|violated|unreachable|decreases]); an exhausted budget is
    [refine/timeout]; any other [unknown] is [refine/unproven]. Each carries the 06 §10 fields:
    [obligation {origin, hypotheses, goal, solver, verdict, rlimit}], [env] (at most 8 binders with
    [refinement] and [source]), and, for [sat], [counterexample {model, may_be_spurious}].

    {b Hypotheses shown} are the slice relevant to the goal: starting from the atoms of the goal
    (binders, measure applications and field reads, taken whole), every hypothesis sharing an atom
    with the slice joins it, to a fixpoint; the implicit [(in_range a)] facts are left out of the
    list (the solver always gets every hypothesis).

    {b Message shape} (10 §4):
    - [sat]: ["cannot show GOAL for NOUN; fails for A=v, B=w"], GOAL in surface syntax ([(<> n 0)]),
      NOUN the origin as a noun phrase ("the divisor of /", "argument 2 of f", "the result of `f`",
      "the requires of `f`", "the assert", "the unreachable arm",
      "the decreases measure at the call to `f`", "field `x` of T", "argument 1 of constructor C",
      "the write to `r`"), and the model values of the [int]/[bool] atoms of the hypothesis slice that
      do not occur in the goal, in order of first occurrence (intermediate [%k] values excluded);
      when there are none, the goal's own atoms; when there are none either, no "; fails for" part;
    - timeout: ["the solver exhausted its budget (rlimit N) on ORIGIN"];
    - unknown: ["the solver returned unknown (REASON) on ORIGIN"].

    {b Intermediate values} ([%k], a value with no name of its own) are shown, in the message, the
    obligation's goal and hypotheses and the model's keys, as their defining term when they have one
    ([(= %k t)] or a guarded [(if (in_range t) (= %k t) true)] among their facts), else as the source
    text of their expression (cut at 60 characters), else as their name as written
    ({!Vc.obligation.names}: a shadowed binder [x%2] reads [x], a fresh argument its parameter, a deep
    component its predicate's binder), else as [_]: no [%] name reaches any text of a diagnostic
    (message, goal, hypotheses, env, actual, model keys, fixes). Two model keys that
    read alike are numbered. A hypothesis that becomes [(= t t)] is not shown; a goal that does says
    which [(in_range t)] it needs.

    {b [may_be_spurious]} is [true] iff the slice or the goal contains an uninterpreted [mul], [mulw],
    [div] or [rem], or applies two different measures to the same term (the measures' definitions, which
    relate them, were not unfolded there). *)

type opts = { rlimit : int; cache : bool }

(** How an obligation is shown (intermediate values replaced). *)
type display = { dp : Logic.prop -> Logic.prop; dt : Logic.term -> Logic.term }

val display : ?src:string -> Vc.obligation -> display

val default_opts : opts
(** [{ rlimit = Solver.default_rlimit; cache = true }] *)

val check_file : ?measures:string list list -> ?src:string -> ?target:Target.t -> Solver.t option -> opts -> Tast.file -> Diag.t list
(** Every obligation of the file's fns (module and functor bodies included), vals, test bodies and module boundaries ({!Vc.check_sig}),
    one unit (06 §4.4) at a time: its κs solved first ({!Liquid.solve}, the unit's budget), the
    solutions put into its obligations ({!Liquid.apply}), then each obligation decided. [src] is the
    file's text, for showing intermediate values and proposing edits ({!Fixes}).
    [measures] as for {!Vc.make} (default: the file's [TMeasure] names). [None] (no z3) is one
    [refine/solver-missing] error. With [target], {!Target.current} is that target for the call (the
    [%in_range] bounds); without it, the current one ([Driver.analyse] sets it). *)

val diagnostic :
  ?src:string -> ?fixes:Fixes.context -> ?spell:(string -> string) -> ?lift:Lift.env -> ?z_verdict:Solver.verdict -> ?mul_instances:int -> ?measure_instances:int -> Vc.obligation -> Solver.verdict -> rlimit:int -> Diag.t option
(** The diagnostic of a decided obligation; [None] for [Unsat]. With [fixes], its ranked {!Fixes.rank}
    (the context's [rlimit] is replaced by [rlimit]). [spell] renames the measures its formulas
    show: [check_file] spells a module measure [M.m] as [m] where the unit's enclosing modules or
    opens have [M] and no other measure is named [m]. [z_verdict] is the verdict of the obligation's
    ℤ-check (the same obligation with [%in_range] true); for a refuted obligation, [Unsat]
    makes the failure [wrap_only] (JSON [obligation.wrap_only], the headline tail, the wrap fixes).
    [mul_instances] is the number of {!Mulax} instances [check_file] appended to the hypotheses;
    when positive it is JSON [obligation.mul_instances] (64 is the cap).
    [measure_instances] likewise counts the {!Measax} instances, JSON
    [obligation.measure_instances] when positive (64 is the cap). With [lift], an application of a
    generated measure reads as its sugar ({!Lift.sugar}) in every text, and
    the generated measures the obligation applies are JSON [obligation.defs]
    (["%forall_1 = (forall ((x : T)) l p)"], numbering order; absent when there is none). *)

val message : ?d:display -> Vc.obligation -> Solver.verdict -> rlimit:int -> string

val refinement_at : ?measures:string list list -> ?src:string -> ?target:Target.t -> opts -> Tast.file -> int list -> string option
(** [nl type --node] (10 §3): the refinement of the local variable at the source path, as the
    checker knows it there: [{x : T | p}] with [p] the facts its binder carries (a parameter's written
    refinement; a [let] local's selfification and callee postconditions; at a join, the κ solution,
    solved with z3 when it is on PATH, else [true]). [None] when the node is not a local variable's
    use or nothing is known of it. Intermediate values are shown as in diagnostics ({!display}; [src]
    is the file's text), so the refinement never names a [%k]. [target] as for {!check_file}. *)
