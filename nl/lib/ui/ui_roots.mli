(** The roots of a Ui program: the arguments of every [Ui.make] call, the
    action-like types and the top-level fns reachable from the roots. Reads [Tast]; depends on
    neither [Lint] nor [Sql_check], so the lints can call it. *)

type role = Init | Update | View | Subs

type root = {
  role : role;
  call : Tast.expr;  (** the [Ui.make] application *)
  arg : Tast.expr;  (** the argument in that role *)
  fns : string list;
      (** the qualified top-level values the argument names, sorted: a [Var] with a [def]; the head
          of a partial application of one; every [def] a lambda references *)
  lambda : int list option;  (** the path of a [Lambda] argument *)
  action : Ty.t option;  (** Update roots: the second parameter type of the update arrow *)
  captures : (string * Tast.expr) list;
      (** a lambda's free locals (marked name, first occurrence); a partial's
          arguments (["#1"], ["#2"] .., the argument); [] for a name *)
}

val is_make : Tast.expr -> bool
(** the expression is the prelude [Ui.make] *)

val roots : Tast.file -> root list
(** In file order, each call's roots in [init update view subs] order. An argument that is neither
    a lambda, a top-level name nor a partial application of one (a local [let] name, a field read)
    yields no root ({!unseen} reports it). A top-level fn passed to a partial is in its [fns].
    Cached by physical file. *)

val unseen : Tast.expr -> (role * Tast.expr) list
(** for a [Ui.make] call, its [update], [view] and [subs] arguments that are not a
    lambda, a top-level name or a partial application of one whose function arguments are
    top-level names; [] for any other expression *)

val mutable_ty : Tast.file -> Ty.t -> bool
(** {!Total.impure_ty} (a capability or a mutable part), or head [Hashtbl.t], [Buffer.t] or
    [Ui.env] *)

val bodies : Tast.file -> Tast.expr list
(** every expression root of the file: fn bodies and contracts, vals, tests, properties, module and
    functor bodies included, in source order *)

val reached : Tast.file -> role list -> string list
(** {!Total.reachable} over the [fns] of the roots in those roles *)

val inside : Tast.file -> role list -> carrier:string list -> path:int list -> bool
(** the carrier's qualified name (module path @ name) is in {!reached}, or [path] has the path of
    one of those roles' root lambdas as a prefix *)

val action_types : Tast.file -> (Ty.path -> Ast.tydef option) -> Ty.path list
(** the Update roots' action heads plus, transitively, every user variant type path that occurs
    in a constructor payload of one; prelude paths and non-variant definitions stop the walk. Sorted. *)

val global_mutable : Tast.file -> string list -> bool
(** the path (module path @ name) names a file [val] whose type satisfies {!mutable_ty} *)
