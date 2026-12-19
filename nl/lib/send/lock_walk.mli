(** Lock bodies, shared by the Send pass ([send/par-in-lock]) and the lints
    over the same typed tree.

    A lock body is the function argument of a prelude [Mutex.with_lock]/[Mutex.swap_lock]
    application as written (an alias or partial application of the lock itself is refused,
    [send/lock-not-applied], see {!unapplied}): a lambda literal, a reference to a same-file
    named function (a top-level [fn], an arrow-typed top-level [val], or a [let]/[letrec]-bound
    function in scope), or a partial application of one; and, transitively, the bodies of the
    same-file named functions that a lock body references (a visited set, so recursion
    terminates). Prelude and imported items and other modules' values are opaque. *)

type body = {
  call : Tast.expr;  (** the with_lock/swap_lock application *)
  mutex : Tast.expr;  (** the mutex argument *)
  fn : Tast.expr;  (** the function argument as written *)
  exprs : Tast.expr list;
      (** every expression reachable, in walk order: [fn] and its subexpressions, plus the bodies
          (and subexpressions) of the same-file named functions they reference, transitively; each
          function once *)
  run : Tast.expr list;
      (** the direct execution path, the reach of [send/lock-order]: [fn]
          called (a lambda literal's body, a named function's body; a [let]- or [val]-bound
          function only when its initialiser is a lambda literal, whose body is followed; any other
          function expression runs before the section and contributes nothing), then every expression not
          under a lambda literal or a [letrec]-bound function's body (only defined there), plus,
          transitively, the bodies of the same-file named functions called in head position of an
          application on the path (fully applied: as many arguments as parameters; an
          under-saturated application only builds a closure), and the body argument of a lock call
          on the path, which that lock runs (a lambda literal, a named function of one parameter,
          or a named function applied to all its arguments but the last, which the lock
          completes); each function once. A lambda only defined and a function only passed as a
          value are not on it (the runtime check covers them); [exprs] keeps the wide reach for
          the lints *)
}

val is_lock : Tast.expr -> bool
(** A call head denoting the prelude [Mutex.with_lock] or [Mutex.swap_lock], by resolution
    ({!Mode.prelude_qname}), never by spelling. *)

val bodies : Tast.file -> body list
(** Every lock call of the file (fn, measure, val, test and property bodies; module and functor
    bodies included), in walk order (source order of the tops, parents before children). *)

val unapplied : Tast.file -> Tast.expr list
(** Every reference to the prelude [Mutex.with_lock]/[Mutex.swap_lock] (by resolution) that is not
    the head of an application to both the mutex and the body, in walk order. Send refuses each
    ([send/lock-not-applied]): an alias or a partial application would hide the lock section from
    {!bodies}, so every section Send and the lints reason about is a direct application. *)

val mutex_key : Tast.expr -> string option
(** A stable key for "the same mutex binder": a variable (a top-level value by its definition
    path, a prelude or imported value by its path, a local by its spelling) or a field read of one,
    transitively ([(. r m)] is the key of [r] then [.m]); [None] for any other expression. Locals
    are keyed by spelling, so two shadowing binders spelled alike share a key. *)

(* Deliberate misses (no data flow): a function-typed {i parameter} of the enclosing function called
    from a lock body is not followed (what it denotes is decided at each call site), nor is a
    function reached through a tuple or record destructuring, or through a data structure. *)

val pat_vars : Tast.pat -> string list
(** The variables a pattern binds. *)

val levels : Tast.file -> Tast.expr -> int option
(** The declared level of a mutex expression: [Some n] when
    the binder is a top-level [val] of this file (by definition path, as {!mutex_key}) or a
    [let] binder (by spelling) whose initialiser is a direct application of the prelude
    [Mutex.new] (by resolution) carrying [~level] as an int literal [n]. A spelling resolves only
    when EVERY binder of it in the file ([let]/[letrec] binder, fn, lambda, pred and property
    parameter, pattern variable) is a [let] levelled at the same literal; a parameter, a field,
    another module's mutex, a non-literal level are [None] ("unknown", never "unlevelled").
    Computed once per file (partially apply it); the returned closure is a table lookup. *)
