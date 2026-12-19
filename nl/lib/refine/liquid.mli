(** Liquid inference (spec 06 §4.3; Rondon, Kawaguchi, Jhala, PLDI'08): the κ-variables {!Vc} places
    are solved by iterative weakening over a finite candidate set Q, one function at a time.

    {b Q} for a κ refining the value [v] of sort [s] with in-scope program binders [B] (its
    {!Vc.kconstraint.kscope}, declaration order) is exactly, in this order, duplicates dropped:
    + [(op v x)] for every [x] in [B] of sort [s], [op] in [= <> < <= > >=] for [int], [= <>] for
      [bool] (as [<=>]) and an uninterpreted sort;
    + [(op v n)] for [n] in [0], [1] ([int] only), [n] outer;
    + [(op (m v) (m x))] for every measure [m] applicable at [s] ({!Vc.kconstraint.kmeasures}, scope
      order) and every [x] in [B] of sort [s], [op] by the measure's result sort;
    + every template of {!Vc.kconstraint.ktemplates} (the atoms of the function's own signature, then
      of its direct callees' signatures in order of first call, then the module's [qualifier]s in
      declaration order), each template variable replaced by [v] or a binder of [B] of its sort
      (the template's [tvalue], if any, by [v]; otherwise [v] at least once), assignments in
      lexicographic order of the variables' choices, at most {!max_instances} per template.

    {b Solving.} Every κ starts as the conjunction of its whole Q. Passes run until one removes
    nothing: for each κ in creation order, each of its clauses in order, the clause's hypotheses
    with every κ application replaced by the κ's current conjunction must imply the current
    conjunction at the clause's head (one solver query); when they do not, every candidate the
    refuting model falsifies is removed at once and the rest re-checked (Houdini pruning),
    and only when the model decides none is each candidate queried on its own, in order,
    the ones not implied ([sat], [unknown], timeout — a weaker κ is sound) being removed. A candidate
    the model falsifies is not implied, so the fixpoint is the same greatest one either way. An unknown
    clause ([chead = None]) removes every candidate. Each removal is one weakening step, so there are at
    most [Σ|Q_κ| <= |Q|·|κ|] steps and [steps + 1] passes.
    Every query goes through {!Solver.check} (cached, budgeted). Same input, same solution. *)

type stats = {
  kappas : int;
  candidates : int;  (** [Σ |Q_κ|] *)
  qmax : int;  (** [max |Q_κ|] *)
  steps : int;  (** candidates removed *)
  passes : int;
  queries : int;  (** solver queries made (cache hits included) *)
}

type solution

val max_instances : int
(** 64. *)

val candidates : Vc.kconstraint -> Logic.prop list
(** Q for one κ, over [v] = its {!Vc.kconstraint.kbinder}, in the order above. *)

val solve :
  Solver.t -> ?cache:bool -> ?measax:(Vc.ctor_fact list -> Logic.decls -> Logic.prop list -> Logic.prop -> Logic.prop list) -> rlimit:int -> Vc.kconstraint list -> solution * stats
(** [measax cfacts decls hyps goal]: the parametric-measure instances (and their field-read facts) of a
    κ query, given the clause's constructor facts ({!Vc.kclause.cfacts}); they are appended to the
    query's hypotheses before {!Mulax}'s, which sees them too. Default: none. *)

val refinement : solution -> string -> Logic.prop
(** The solved refinement of a κ, over its binder and formals ([True] for an unknown κ). *)

val resolve : solution -> Logic.prop -> Logic.prop
(** Every κ application replaced by the κ's refinement at its arguments. *)

val apply : solution -> Vc.obligation -> Vc.obligation
(** {!resolve} on the hypotheses, the goal and the binders' shown refinements; hypotheses that become
    [true] are dropped. *)

val has_kappa : Logic.prop -> bool
(** Whether the proposition holds a κ application. *)

val none : solution
(** No κ solved: {!resolve} makes every κ application [true] (a weaker refinement is sound). *)

val eval : Solver.model -> Logic.decls -> Logic.prop -> bool option
(** The formula's truth in a model ([None]: the model does not decide it), as the weakening's
    pruning evaluates candidates. *)
