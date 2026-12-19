(** Ranked fix suggestions for a refinement diagnostic (spec 06 §10).

    The goal {e over the parameters} is the goal with every other binder replaced by its defining
    term (an equation [(= x t)] among the hypotheses, a guarded one [(if (in_range t) (= x t) true)],
    or an intermediate value's definition), repeatedly; [(<> (m x) 0)] for a non-negative prelude
    measure ([len], [alen], [slen]) reads [(> (m x) 0)]. It is {e over parameters only} when every
    binder it names is a parameter of the function.

    Kinds, in rank order per code ([refine/precondition | postcondition | violated | unreachable |
    decreases | timeout | unproven]):
    - [strengthen_precondition] (maybe, local; precondition, violated, decreases): when the goal is over
      parameters only; the edit replaces the type of the last parameter it names with that type
      refined by the goal (binder: the first letter of the type's head, [v] on a clash; an existing
      top refinement is conjoined). Title: ["require a non-empty list"] (array, string) for
      [(> (len x) 0)] ([alen], [slen]), else ["require GOAL"].
    - [weaken_postcondition] (hint, local, no edits; postcondition): ["weaken the result refinement of `f`"].
    - [guard_and_return_result] (hint, structural; precondition at an operation whose source text is
      known): the operation replaced by [(if NOT-GOAL (Error Empty) (Ok OP))]. Title: ["return Error
      on the empty list"] for a non-emptiness goal, else ["return Error unless GOAL"].
    - [add_assert_step] (hint, local, no edits; postcondition, violated, timeout, unproven):
      ["add (assert GOAL) before the failing expression"].
    - [annotate_local] (hint, local, no edits): the goal names a local whose known refinement is
      [true]: ["annotate the local `x` with the refinement it needs"].
    - [match_to_unfold] (hint, local, no edits): the goal applies a user measure [m] to a binder [x]
      of which no hypothesis says more than non-negativity: ["match on x so that m unfolds"].
    - [add_measure] (hint, local, no edits; every refuted code): ["only if the needed fact is not
      expressible with existing measures"].
    - [bound_result], [bound_length], [bound_operand] (hint, local, no edits; only with [~wrap_only:true],
      in this order and then [add_assert_step]; [weaken_postcondition] and the other fixes are
      omitted): a bound for the ensures of `f` (postcondition), a requires bound on a [len]/[alen]/[slen]
      measure occurring in the obligation, and one per int term under a wrapped [+]/[-]/[*] that no hypothesis
      bounds from above (a parameter or local, or a record field). [N] is left to the author.
    - [raise_budget] (hint, local, no edits): only for [refine/timeout], always last:
      ["raise the budget: (budget 2N)"] for the current rlimit [N]. *)

type param = { pname : string; pty : Ty.t; pwritten : Ast.ty; ppath : int list  (** the type's node *) }

type context = {
  file : string;
  params : param list;  (** the function's, in order ([[]] for a val or a test) *)
  src : string option;  (** the source text, for proposed edits *)
  rlimit : int;
}

val over_params : Vc.obligation -> Logic.prop
(** The goal over the parameters (as far as definitions reach). *)

val rank : ?dp:(Logic.prop -> Logic.prop) -> ?wrap_only:bool -> Vc.obligation -> Solver.verdict -> context -> Diag.fix list
(** [[]] for [Unsat]. [dp] shows the goal as the message does (intermediate values [%k] replaced by
    what they stand for, {!Refine.display}), so a fix never names a [%k]. *)

val source_text : string option -> Loc.span -> string option
(** The text of a span, whitespace runs collapsed to one space; [None] without a source, for a
    dummy or out-of-range span. *)
