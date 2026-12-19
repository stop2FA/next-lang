(** Structural termination over the typed tree (04 §2 rule 1). *)

type rel = Lt | Eq

type env
(** var -> (parameter index * rel), scoped; every binder is recorded, so a rebinding shadows *)

val iterators : (string list * string * int * (int * int) list) list
(** (module path, nl name, fn argument position, [(element offset from the end of the fn
    argument's parameters, collection argument position)]) *)

val converters : (string list * string) list
(** size-preserving conversions; argument 0 is the collection *)

val destructors : (string list * string * int) list
(** views whose result's sub-terms are sub-terms of the argument at the position *)

val prelude_item : string list -> string -> Env.value_info option
val table_names : unit -> (string list * string) list

val tables_doc : unit -> string
(** the three tables as Markdown, for spec 04 §2 *)

type shape = SVar of string | SField of shape * string | STuple of shape list | SNone

val shape_of : Tast.expr -> shape
(** [Var] -> [SVar]; immutable [Field] -> [SField]; [Tuple] -> [STuple]; else [SNone] *)

val rel_of : env -> shape -> (int * rel) option

val bind_pat : env -> shape -> Tast.pat -> env
(** the clause pattern's variables against the scrutinee's shape *)

type call = { site : Loc.span * int list; callee : int; args : (Tast.expr * (int * rel) option) list }

val children : Tast.expr -> Tast.expr list
(** an expression's immediate subexpressions, in source order (a match's guards and arm bodies) *)

val calls : ?labels:(int * Tast.plabel list) list -> group:(string * (int * int)) list -> params:string list -> Tast.expr -> call list
(** every call to a group member (nl name -> index, arity) in a body whose parameters are [params],
    with each argument's relation; bare occurrences are calls with no arguments. [labels]: each
    member's parameter labels by index; a defaulted optional's [Some e] argument is [e]
    ({!Tast.param_value}), any other argument of one unrelated *)

val check_group : report:(Diag.t -> unit) -> Tast.fn list -> unit
val check_file : ?src:string -> report:(Diag.t -> unit) -> Tast.file -> unit
(** Termination, partial-in-logic and the lemma rules (06 §5): statement-only calls with atom
    arguments ([refine/lemma-in-value], [refine/lemma-arg], the argument's text read from [src]), and
    a lemma's totality and purity ([total/lemma-partial], [total/lemma-impure]). *)

val lemma_nli_uses : Tast.file -> (Tast.expr * Env.value_info) list
(** every prelude or .nli item that lemma-reachable code (each lemma's body and the user fns it
    reaches) calls or passes on: the occurrence and its item, in walk order, repeats included *)

val call_graph : Tast.file -> (string * string list) list
(** every fn and val of the file by qualified name ([M.N.f]; top level unqualified) -> the sorted
    callees it mentions (calls and bare occurrences, user items and prelude items), sorted by name;
    test and property bodies are not part of the graph *)

val interop_partials : Tast.file -> (string * Loc.span * int list) list
(** prelude items marked [(partial)] that the file mentions: qualified name, first use (span and path); sorted *)

val callers : (string * string list) list -> string -> string list
(** the transitive callers of a node in a call graph, sorted, excluding the node itself *)

val reachable : Tast.file -> string list -> string list
(** the given roots plus every node of {!call_graph} they reach (through user nodes; prelude
    callees are not nodes), sorted *)

val impure_ty : Tast.typedef list -> Ty.t -> bool
(** 04 §4: a capability (Eio, Par) or a mutable type (ref, array, atomic, mutex, domain_local, a
    record of [typedefs] with a mutable field), at the head or in an argument *)

val partials : Ast.top list -> (string * Loc.span * int list * string) list
(** the [(partial "reason")] fns of the expanded core: qualified name, form span and path, reason; sorted *)

val outer_cache : ((string * (string * Ty.t) list * Ty.lbl list * Tast.expr) list * (string * (int * rel) option option) list * (int * rel) option list list) list ref
(** The [letrec_outer] memo, keyed physically by node; process state reset by {!State.reset}. *)

val vars_cache : ((string * (string * Ty.t) list * Ty.lbl list * Tast.expr) list * string list) list ref
(** The unqualified variables of a [Letrec] node, memoised by node; reset by {!State.reset}. *)
