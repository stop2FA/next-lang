(** lint/consume-once: in one root, a local binder whose type is a tracked typestate (a type of the file
    or of a user .nli import, not once and not a prelude type, with a state parameter: phantom by
    non-use, its own position of the type's self-application excepted; atom-indexed in every same-file
    GADT constructor result; an unshimmed .nli opaque type's parameters; a shim's (phantom ..) names) is
    passed at a consuming position of a transition (a saturated call of a same-file fn or a user .nli val
    whose written parameter and result, unwrapped through option, result, Outcome.t and tuples, are that
    type with state arguments that are atoms or variables, at least one an atom; not a borrowed position)
    and then used again on some path. One report per binder per root, at the first stale use, naming the
    consuming callee. Depends on Tast, Ty, Env, Nli and Diag, never on Lint. *)

(** [check f ?carrier ~sig_of ~report root]: walk [root] (a fn, val, test or property body) of [f].
    [carrier]: the enclosing fn's or val's path ([] for a test, the default), named in the hint;
    [sig_of p]: the same-file fn at the value path [p] (a [Var]'s [def]); [report ~also ~node mk]:
    report [mk ()] at [node] unless an allow suppresses it, [also] the type-level allows of the
    consumed value's same-file type declaration; it returns [false] when it does not take the
    report at all (a macro template node), and the binder then stays unreported for a later use. *)
val check :
  Tast.file ->
  ?carrier:string list ->
  sig_of:(string list -> Tast.fn option) ->
  report:(also:(int list * (string * string) list) list -> node:Tast.expr -> (unit -> Diag.t) -> bool) ->
  Tast.expr ->
  unit

(** [tracks f]: some type of [f] or of its imports is a tracked typestate; otherwise {!check} does
    nothing (computed once per file, physical identity). *)
val tracks : Tast.file -> bool

(** The message: binder, callee and type head each clipped to 20 bytes (UTF-8 safe). *)
val message : binder:string -> callee:string -> head:string -> string

(** The per-file summary [nl scope] reads: [tracked], the tracked typestates of
    the file and its imports (the paths with state parameters, sorted); [transitions], the same-file
    fns (modules and functors included) that are transitions by declaration — a saturated call's
    transition positions minus the fn's own [(borrow ..)] ones are non-empty — as their module path
    and name joined with [.] (the file's module name dropped), plus each user [.nli] val a root names
    (fn, measure, val, test and property bodies; not contracts) that is one by use, as its nl path
    ([M.item]); sorted, deduplicated. Empty when the file tracks nothing ({!tracks}). It reads the
    analysis {!check} shares (physical identity) and changes nothing the lint reports. *)
type summary = { tracked : Ty.path list; transitions : string list }

val summary : Tast.file -> summary
