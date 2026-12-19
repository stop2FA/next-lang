(** The refinement logic: QF_UFLIA (spec 06 §2.1, §2.2) and its SMT-LIB2 encoding.

    Integers are ℤ; [int] binders are bridged to the 63-bit program [int] by {!in_range} and
    {!guarded_arith}. Every type other than [int] and [bool] is an uninterpreted sort. *)

type sort =
  | Int
  | Bool
  | U of string
      (** An uninterpreted sort, named by the fully applied erased type:
          [list<int>], [list<option<char>>], [M.t<int,bool>], [tuple<int,string>]. *)

(** Terms (06 §2.3 [e]). *)
type term =
  | Num of int
  | Var of string  (** a binder; its sort comes from the [decls] given to {!to_smt} *)
  | Add of term * term
  | Sub of term * term
  | Neg of term
  | Scale of int * term  (** ["(* k e)"] / ["(* e k)"] with a literal (or logic-constant) factor *)
  | Div of term * int  (** OCaml truncating [/] by a nonzero literal, not SMT-LIB Euclidean [div] *)
  | Mod of term * int  (** OCaml truncating [mod] (sign of the dividend) by a nonzero literal *)
  | MulU of term * term
      (** [mul]: the ℤ product of two non-literals (06 §2.2). Uninterpreted in the solver; the ground
          instances of {!Mulax} are its theory. *)
  | MulW of term * term
      (** [mulw]: the wrapped (63-bit) program product of two non-literals, a second uninterpreted symbol;
          equal to [mul] under [(in_range (mul a b))] by the bridge fact the encoder emits.
          No fact about [mul] ever mentions [mulw]. *)
  | DivU of term * term  (** uninterpreted [div] *)
  | RemU of term * term  (** uninterpreted [rem] *)
  | Measure of string * sort * term list
      (** [(m e ...)] with its result sort; the solver symbol is instantiated per argument sorts *)
  | Field of term * string * sort  (** [(. e f)], an immutable record field, with the field's sort *)
  | Ite of prop * term * term
  | Prop of prop  (** a [bool]-sorted term built from a formula, e.g. a measure argument *)

(** Formulas (06 §2.3 [p]). [bool]-sorted values are formulas: [(= p q)] on [bool] is {!Iff}. *)
and prop =
  | True
  | False
  | Holds of term  (** a [bool]-sorted term: a bool binder, bool measure application or bool field *)
  | Not of prop
  | And of prop list
  | Or of prop list
  | Imp of prop * prop
  | Iff of prop * prop
  | PIte of prop * prop * prop
  | Eq of term * term  (** on [int] or an uninterpreted sort, never [bool] *)
  | Lt of term * term
  | Le of term * term
  | Gt of term * term
  | Ge of term * term
  | In_range of term  (** [(in_range e)]: [lo <= e <= hi] with [(lo, hi) = int_range ()] *)

val int_range : unit -> int * int
(** The range of [int] on the current target ({!Target.current}): [-2^62, 2^62 - 1] native,
    [-2^31, 2^31 - 1] under melange. Read on every call. *)

val ty_name : Ty.t -> string
(** The sort name of a type: its printed head and arguments; a locally abstract or arm-local
    constant is [$abs]{i id}, which no user type can spell. *)

val sort_of_ty : Ty.t -> sort
(** [int] → [Int], [bool] → [Bool], anything else → [U name] (links followed; an unbound type variable
    is named [']{i id}). *)

val sort_name : sort -> string
(** [Int] → ["int"], [Bool] → ["bool"], [U s] → [s]. *)

val in_range : term -> prop

val guarded_arith : term -> term -> prop
(** [guarded_arith v e] = [(if (in_range e) (= v e) true)]: the result refinement of a program-level
    [+], [-], [neg] or literal [*] whose ℤ meaning is [e] (06 §2.2). The [(in_range v)] fact comes with
    the binder [v]. *)

val to_string : prop -> string
(** The formula in surface syntax, for diagnostics ([(len xs)], [(. p x)], [(mul x y)], [(in_range e)]). *)

val term_to_string : term -> string

val term_to_surface : term -> string
(** As {!term_to_string}, but [mul] prints as the surface [( * a b)] (counterexample keys). *)

val to_surface : prop -> string
(** As {!to_string}, but [(not (= a b))] prints as the surface operator [(<> a b)] and [mul] as the
    surface [( * a b)] (for messages and fix titles: the text is valid nl). [mulw], the internal
    wrapped product, keeps its name. *)

val to_obligation : prop -> string
(** As {!to_surface}, but [mul] stays [(mul a b)]: the obligation JSON's [hypotheses] and [goal], where
    the ℤ product and the wrapped [mulw] are told apart. *)

type decls = (string * sort) list
(** The sort of every binder ([Var]) that may occur. Binders that do not occur are not declared. *)

val preamble : ?z:bool -> unit -> string
(** The fixed definitions every script starts with: [%in_range] over the current target's integer
    range ({!int_range}; with [z], [true]: the ℤ-check) and the [%mul]/[%mulw]/[%div]/[%rem]
    declarations. *)

val to_smt : ?model:bool -> ?z:bool -> decls -> prop list -> prop -> string
(** [to_smt ?model decls hyps goal]: the SMT-LIB2 script body for the obligation [hyps ⊢ goal]: sort
    declarations, the fixed [%in_range] definition and [%mul]/[%mulw]/[%div]/[%rem] declarations, binder and
    function declarations, one [(assert h)] per hypothesis in the order given, [(assert (not goal))],
    [(check-sat)], and [(get-model)] unless [~model:false]; with [~z:true] the definition is
    [(define-fun %in_range ((x Int)) Bool true)], the plain-ℤ reading of the overflow-only check. A driver asks
    for the model only after [sat]; after [unsat] Z3 answers [(get-model)] with an error. Options and
    [(set-logic)] are the caller's.

    Deterministic: sorts, binders and function symbols are declared in order of first occurrence
    (hypotheses, then goal), independent of the order of [decls] and of names.

    Symbols: nl identifiers never contain [%], so every symbol the encoder invents does.
    - a binder [x] is [x] when that is a simple SMT-LIB symbol, [|x|] otherwise ([x'] → [|x'|]);
      an SMT-LIB/Z3 reserved word gets a trailing [%] ([div] → [div%]), a leading [@]/[.] a leading [%];
      [|] and [\\] inside a quoted symbol are written [%7C] / [%5C];
    - a sort [U s] is [s] under the same rules ([list<int>] is simple; [M.t<int,bool>] is quoted);
    - a measure [m] at argument sorts [s1..sn] is [m%s1,..,sn] ([len%list<int>]);
    - a field [f] of record sort [r] is [%f%r];
    - the internal symbols are [%in_range], [%mul], [%mulw], [%div], [%rem].
    @raise Invalid_argument for a [Var] missing from [decls]. *)

val canonical : string -> string
(** The cache form of a script (06 §9): every declared constant ([(declare-const x S)]) is renamed
    [%0], [%1], ... in order of first occurrence. Nothing is reordered: hypotheses stay in generation
    order. Idempotent. *)

val canonical_names : string -> (string * string * string) list
(** The renaming {!canonical} applies, in order of first occurrence: (the constant as written, its
    identity ([|x|] is [x]), its canonical name [%k]). The cache stores a model under the canonical
    names and gives it back under the names of the script that hits it. *)

val subst : (string * term) list -> prop -> prop
(** [subst [(x, t); ...] p]: every [Var x] replaced by [t], simultaneously (the replacements are not
    rewritten again). The logic has no binders, so there is no capture. *)

val subst_term : (string * term) list -> term -> term

val map_term : (term -> term option) -> term -> term
(** [map_term f t]: [t] with every subterm [u] for which [f u = Some u'] (tried outermost first)
    replaced by [u']; the replacement is not rewritten again. *)

val map_prop : (term -> term option) -> prop -> prop

val rename_measures : (string -> string) -> prop -> prop
(** Every measure application [(m e ...)] renamed to [(f m e ...)], arguments included. *)

(** {2 Solver symbols} (for reading a model back) *)

val smt_var : string -> string
(** The SMT-LIB symbol of binder [x], as {!to_smt} declares it. *)

val smt_measure : string -> sort list -> string
(** The symbol of measure [m] at argument sorts [ss] ([len%list<int>]). *)

val smt_field : string -> sort -> string
(** The symbol of field [f] of record sort [r] ([%f%r]). *)

val term_sort : decls -> term -> sort
(** The sort of a term. @raise Invalid_argument for a [Var] missing from [decls]. *)
