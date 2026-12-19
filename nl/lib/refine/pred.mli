(** The predicate grammar (spec 06 §2.3, §2.4): a refinement or contract s-expression
    to a {!Logic.prop}, or the error [refine/bad-pred].

    Contracts are typechecked as program expressions by Infer before this runs; [parse] is the
    logic-side check that the expression is in the grammar, and its translation. *)

type field = { fsort : Logic.sort; mutable_ : bool }
(** A record field: its sort and whether it is [mutable] (mutable fields never appear in predicates). *)

type pred = { params : (string * Logic.sort) list; body : Sexp.t }
(** An inline predicate [(pred q ((x : T) ...) p)]: expanded at each use by parsing [body] with the
    parameters bound to the arguments. *)

type scope = {
  binders : (string * Logic.sort) list;
      (** The binders a predicate may name, innermost first (the first match wins): the refined binder,
          the earlier named arguments of the same arrow (see {!arg_scope}) and the parameters of the
          enclosing fn. A binder of sort [U "float"] is rejected when named. *)
  consts : (string * int) list;
      (** Logic constants: top-level [(val c : int n)] with an integer-literal body (06 §2.4); [c]
          denotes [n]. Binders shadow constants. *)
  measures : (string * (Logic.sort list -> Logic.sort option)) list;
      (** Measures by name (as written, possibly qualified): given the argument sorts, the result sort,
          or [None] if ill-sorted. A function, so a polymorphic measure ([len] over every [list<_>]) is
          one entry; the solver symbol is instantiated per argument sorts by {!Logic.to_smt}. *)
  preds : (string * pred) list;
      (** Inline predicates in declaration order. A pred body sees its parameters, [consts], [measures],
          [fields] and only the preds declared before it (so expansion terminates); never [binders]. *)
  fields : Logic.sort -> string -> field option;  (** Record field [f] of a record sort, if any. *)
  canon : string -> string;
      (** The solver symbol of a measure written [m] ([Fun.id] when names are already canonical): a
          parsed application is [Measure (canon m, ..)]. A logic-transparent prelude function
          ([List.length]) is always the prelude measure ([len]), never renamed: it is looked up under
          its own spelling when [measures] lists it, else under the prelude name. *)
  arity : string -> int option;
      (** The number of extra parameters of a parametric measure written [m],
          [None] for an unparametric one or an unknown name. An application with another number of
          arguments is "measure `m` takes N extra arguments". *)
  quant : (quant -> string) option;
      (** The lowering of the quantifier sugar: given a quantifier, the name of
          its generated measure ([%forall_N], [%exists_N], [%sum_N]); [None]: the sugar is
          "quantifier or lambda" like any other quantifier. *)
  tysort : Sexp.t -> Logic.sort option;
      (** The sort of a type as written (a quantifier's binder type [T]), [None] when it cannot be
          resolved (a type variable, an abstract type, a quoted node the typer already checked): a
          resolved sort other than the list's element sort is "the binder of `forall` is `(x : T)`
          but `l` is a `(list U)`". *)
}

(** A quantifier [(forall ((x : T)) l p)], [(exists ((x : T)) l p)] or [(sum ((x : T)) l e)], lowered
    after every other expansion of the predicate (preds inlined, aliases expanded): [elem] is the
    element sort (the list's), [psorts] the parameters' sorts, [body] the body with the element as
    [Var "%0"] and the parameters as [Var "%1"] .. ["%n"] (a sum's body is [(= %s e)]), [key]
    {!quant_key} of these (two quantifiers with the same key are the same measure), [written]
    the sugar as written at this occurrence. *)
and kind = Forall | Exists | Sum

and quant = { kind : kind; elem : Logic.sort; psorts : Logic.sort list; body : Logic.prop; key : string; written : Sexp.t }

val kind_name : kind -> string
(** ["forall"], ["exists"], ["sum"]. *)

val quant_key : kind -> Logic.sort -> Logic.sort list -> Logic.prop -> string
(** The identity of a generated measure: kind, element sort, parameter sorts and positional body. *)

val pos_elem : string
(** ["%0"], the element in a positional body. *)

val pos_param : int -> string
(** [pos_param i] (0-based): ["%1"] for the first parameter. *)

val sum_res : string
(** ["%s"]: a sum's positional body is [(= %s e)]. *)

val quant_shape : Sexp.t list -> (string * Sexp.t * Sexp.t) option
(** The arguments [((x : T)) l body] of the sugar: [x], [l], [body]; [None] for any other shape (it
    stays "quantifier or lambda", or, for [sum], an application of a measure named [sum]). *)

val arg_scope : scope -> (string option * Logic.sort) list -> int -> refined:string * Logic.sort -> scope
(** [arg_scope base args i ~refined:(v, s)]: the scope of the refinement [{v : T | p}] of argument [i]
    (0-based) of an arrow whose arguments are [args] (name if named, sort): [v], then the named
    arguments before [i] (nearest first), then [base.binders]. A later-named argument, and argument
    [i]'s own name, are not in scope (02 §3.2). [i = List.length args] is the result's scope. *)

val parse : scope -> Sexp.t -> (Logic.prop, Diag.t) result
(** A bool predicate. Rejections are [refine/bad-pred] at the offending node, with message one of
    - "program function `f` called in a predicate" (with the hint "preds are non-recursive and must be
      declared before use" when [f] is a pred used in its own body or before its declaration)
    - "float binder `x`" (and, for the other positions of a float value (06 §2.1), "float field `(. p w)`",
      "float measure `m`" (result or argument sort), "float parameter `x`" (of an expanded pred))
    - "non-literal divisor `y` in `(/ x y)`" (also [mod]; a divisor is a nonzero literal or logic constant)
    - "mutable field `(. r f)`"
    - "unbound binder `z`"
    - "quantifier or lambda"
    - "nested quantifiers are not supported in v0; declare a measure for the inner one"
    - "the binder of `forall` is `(x : string)` but `l` is a `(list int)`" (also [exists], [sum])
    - "the body of `forall` may not mention the list `l` itself; bind what you need to a parameter"
      (also [exists], [sum]; [l] the list as written)
    - "measure `m` takes N extra arguments" (["1 extra argument"]): a parametric measure applied to
      another number of arguments
    - "`(= p q)` compares different sorts" (also [<>])
    with the actual text in backquotes, or, for anything else outside the grammar (arity, a zero
    divisor, an [int] operator on a non-[int], a string literal, ...),
    "`e` is not in the predicate grammar (06 §2.3): <reason>".

    Logic-transparent prelude functions: [(List.length l)] is [(len l)],
    [(Array.length a)] is [(alen a)], [(String.length s)] is [(slen s)] (these measures must be in
    [measures]); [(Int.abs x)] is [(if (< x 0) (neg x) x)], [(Int.max x y)] is [(if (>= x y) x y)],
    [(Int.min x y)] is [(if (<= x y) x y)].

    [( * k e)] / [( * e k)] with a literal or logic-constant [k] is [Scale]; [( * a b)] with neither side
    one is the ℤ product [MulU]. *)
