(** Ground instances of parametric measures (spec 06 §3.1a).
    A measure with extra parameters [(measure m ((x : T) (k1 : S1) .. (kn : Sn)) ..)] has no
    equation at a constructor or a match arm, because the extra arguments are known only from the
    applications in the obligation; the checker records constructor facts there instead
    ({!Vc.ctor_fact}) and this module turns them into hypotheses at obligation time, as {!Mulax}
    does for [mul]. No quantifier is ever produced: the obligation stays QF_UFLIA. *)

val cap : int
(** 64: at most this many instances per obligation (separate from {!Mulax}'s cap). *)

val instances :
  Lift.env -> mp:string list -> ?abstract:string list -> decls:Logic.decls -> Vc.ctor_fact list -> Logic.prop list -> Logic.prop -> Logic.prop list
(** [instances env ~mp ~abstract ~decls cfacts hyps goal], for an obligation written in module [mp]:
    for every application [(m v k1 .. kn)] of a parametric measure ([n >= 1], {!Lift.param_arity})
    in [hyps @ [goal]], in order of first occurrence (outer before inner, left to right), in this
    order:
    + for every constructor fact [(cf_v, C, args)] of [v]'s class, in [cfacts] order, the arm
      equation of [m] for [C] at [v] with [args] and [k1 .. kn] ({!Lift.arm_eq}); [v]'s class is
      its class under the hypotheses' top-level equalities [(= a b)] ([And] conjuncts included,
      nothing under [=>], [or], [not], [<=>] or [if]) on uninterpreted sorts ([decls] gives the
      sorts), the representative of a class its first-occurring term: a fact on any member serves
      every member, and the instance is stated on [v] itself, never on the representative;
    + [(>= (m v k1 .. kn) 0)] when [m] is a non-negative [int] measure independent of its extra
      parameters ({!Lift.param_nonneg});
    + when [m] is declared in [mp] or an enclosing module, its transparent record equation at [v]
      ({!Lift.transparent_app}).
    Then the same over the applications the new instances introduce (the recursive [(m t k1 .. kn)]
    when [t] has a constructor fact), round after round. A fact that applies a measure of
    [abstract] (canonical names of measures declared in a signature) outside its module ([mp] not
    under the measure's module) is left out, as {!Vc}'s constructor equations are.
    Duplicates are dropped; at most {!cap} instances, generation stops there. Its length is the
    obligation JSON's ["measure_instances"]. Deterministic: a pure function of its arguments. *)
