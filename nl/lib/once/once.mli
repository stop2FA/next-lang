(** The Once pass: phase [once], run by [Driver.analyse] after the send pass on every file that
    typed and {!mentions} a once type. It reads [Tast] and never rewrites it, so emission does not depend on it.

    Every fn body, val body, test and property body, module and functor body is walked with binder
    identity (a [Var] that is a local resolves lexically to its binder, as in the send pass). A
    binder whose type is once ([Ty.once] with the file's once types and, inside an [(affine a)] fn,
    the cells of [a]) has a state per path: [Live], [Consumed] (at a site) or [Maybe] (consumed on
    some path of a join, at a site, and not on the path starting at another). [if] and [match] arms
    start from the state before them and join pointwise (Consumed and Live give Maybe); an arm that
    ends in [todo] or [unreachable] is excluded from the join. A [let?] binding's Error path
    ends the fn there.

    - R-use: a consuming occurrence of a binder that is Consumed or Maybe is [once/reused]
      ("`c` was consumed at L:C; used again here", or "`c` may already be consumed (arm at L:C)"),
      with the earlier site as secondary.
    - R-consume: an occurrence as an expression consumes (an argument, the result, a component, a
      [let] initialiser, a scrutinee, a field receiver); [(let ((_ c)) ..)] and a [_]-prefixed
      binder are explicit drops.
    - R-borrow: an argument at a parameter the callee's [(borrow ..)] names (by position of
      its written arrow, labels stripped) is a read: the binder must be unconsumed after the call's
      consuming arguments (so [(f c (close c))] is [once/reused]); a non-binder once argument there
      is dropped ([once/dropped]). In the fn's body a borrowed parameter may be read (a borrowed
      argument, a field read whose type is not once, a scrutinee whose arms bind no once part, a
      guard); any other use is [once/borrow-escape].
    - R-guard: a guard is a borrow context: reads are allowed, a consuming use is
      [once/guard]. An [as] pattern over a sub-pattern binding a once value is [once/as-duplicate].
    - R-capture: a lambda or letrec member mentioning a once binder bound outside it is
      [once/captured]; inside a compiler eta-expansion it is [once/partial], as is a once argument
      of an application with fewer arguments than the callee's arrow arity. A top-level [val] of
      once type is [once/toplevel].
    - R-drop (a warning): at a scope end a binder still Live ("no path of its scope consumes it")
      or Maybe (naming the path that does not consume it) is [once/dropped]; at a [let?] binding
      every owned once binder still Live or Maybe is [once/dropped] ("`ch` is dropped on the Error
      path of `let?` at L:C; ..").
    - R-poly: at every occurrence of a top-level user value, sig or functor-parameter value
      ([Tast.file.uvals]) or [.nli] value ([Var.nli]), each quantified variable of its scheme
      instantiated with a once type must be listed in its [(affine ..)]; else
      [once/polymorphic] ("`List.map` is not affine in `a`").
    - R-eq: a prelude comparison ([=], [<>], [<], [<=], [>], [>=], [compare]) with a once
      operand is [once/compared].
    - Containers (at construction sites): a list literal, a [::] or a [ref] holding a once
      value, a constructor or record of a type that is neither once nor pass-through holding one,
      and a once type whose definition puts a parameter under a container instantiated with a once
      type ([(w conn)] for [(type (w a) once (record (v : a) (l : (list a))))]) are
      [once/in-container]; so is an annotation [(: e T)] inside an [(affine a)] fn whose [T] puts
      [a] in a container.

    Specification terms ([requires], [ensures], [decreases], [assert], [assume], measures, predicates,
    qualifiers, invariants) are walked as borrow contexts: a read is not a use, a
    consuming occurrence is [once/guard], and their state is discarded. *)

val mentions : Tast.file -> bool
(** The gate, over declarations only: the file declares, imports or receives through a functor
    parameter (or makes by a functor application) a once type ([Tast.file.once_types]), or has an
    [(affine ..)] fn; or it uses a prelude once type ([Sql.conn]): a type declaration,
    a fn's parameter or result, a val's type, a lambda parameter, or the instance of a prelude or
    imported value mentions it. False for every file that never says [once], [(affine ..)] or uses
    such a value. *)

val check_file : src:Sexp.top list -> Tast.file -> Diag.t list
(** Sorted by [Diag.sort]. [src]: the expanded top-level forms (reserved for written-type spans). *)
