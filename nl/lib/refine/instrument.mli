(** Runtime instrumentation (spec 06 §8): a Tast -> Tast pass that Emit runs
    only under [--runtime-checks]. It also checks the refinements written on top-level fn parameters and results (labels
    [FILE:L:C: requires PRED] / [FILE:L:C: ensures PRED], parameters outermost) and the refined
    items of {!Boundary} at their calls. It turns every [Assert p] into [RuntimeCheck ("FILE:L:C: assert P", p, ())],
    every [Assume p] into [()], and wraps each fn body with its [requires]/[ensures] contracts, labelled
    [FILE:L:C: requires P] / [FILE:L:C: ensures P] at the written predicate (11 §3).
    [Div]/[Rem] are checked nodes on their own and are left as they are. *)

val contracts : Tast.fn -> Tast.expr
(** [f.body] wrapped with [f.contracts]: requires outermost in attribute order, then
    [let result = body in] the ensures checks in attribute order around [result]. Nothing else in
    the body is rewritten. *)

val file : Tast.file -> Tast.file
(** Instrument every fn, val, test and property body of the file, module and functor bodies
    included. An instrumented fn carries its contracts in its body and an empty [contracts]. *)

val skipped : Tast.file -> Diag.t list
(** The warnings [refine/runtime-check-skipped] that {!file} raises (06 §8): a refinement of a
    signature or of a [Boundary] item whose predicate has no executable form (it calls an abstract
    measure, or names nothing executable in scope) is not checked at run time. One per predicate, at the
    predicate's span. *)
