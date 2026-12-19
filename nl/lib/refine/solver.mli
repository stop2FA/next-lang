(** The Z3 driver (spec 06 §9): one [z3 -in -smt2] process per file, a deterministic resource
    budget per obligation, a wall-clock safety net, and a SHA-256 verdict cache.

    Protocol per obligation: [(reset)], the fixed options, [(set-option :rlimit N)], [(set-logic QF_UFLIA)],
    the script (which must end at [(check-sat)]), then [(echo)] sentinels delimit every reply, so the driver
    never depends on how many lines a script prints. After [sat] it sends [(get-model)]; after [unknown],
    [(get-info :reason-unknown)]. *)

type t

(** A model entry, with every value rendered as text: integers as [5] / [-5], booleans as [true] /
    [false], values of an uninterpreted sort [S] as [<S#k>] (Z3's [S!val!k]), anything else as its
    s-expression. *)
type model_entry =
  | Const of { name : string; sort : string; value : string }  (** [(define-fun x () Int 5)] *)
  | Fn of { name : string; sort : string; cases : (string list * string) list; default : string }
      (** A measure/uninterpreted function ([len%list<int>]): [(args, value)] cases in z3's order, [sort]
          is the result sort, [default] the value on every other argument tuple. Bodies not of the
          [(ite (= x!0 v) r rest)] shape give no cases and the rendered body as [default]. *)

type model = model_entry list

type verdict =
  | Unsat  (** the obligation is proved *)
  | Sat of model  (** refuted; the model is the counterexample *)
  | Timeout  (** the rlimit budget (or the wall-clock safety net) was exhausted *)
  | Unknown of string  (** z3 gave up for another reason (its [:reason-unknown]) *)

val z3_version : string
(** ["4.13.3"], the pinned version (part of the cache key). *)

val default_rlimit : int
(** 5 000 000. *)

val start : unit -> (t, [ `Missing ]) result
(** Locates [z3] on [PATH] and spawns it. [Error `Missing] when there is none. *)

val version : t -> string
(** The version z3 reported at start; the caller warns ([refine/solver-version]) when it is not
    {!z3_version}. *)

val detected : unit -> string
(** The z3 version, probed once per process: ["missing"] when there is no [z3] on [PATH], else a
    solver is started, its {!version} read and the solver stopped. *)

val on_script : (string -> unit) ref
(** Test hook, default [ignore]: called once with each script actually sent to z3, never on a cache hit. *)

val check : t -> ?cache:bool -> ?rlimit:int -> ?wall_s:float -> script:string -> unit -> verdict
(** Decides the script. [cache] (default [true]) consults and fills {!Cache}; a hit does not touch z3.
    [rlimit] defaults to {!default_rlimit}; [wall_s] (default 10.) kills the process and gives [Timeout]
    (not cached); the next [check] transparently restarts z3. *)

val spawns : t -> int
(** How many z3 processes this [t] has started (observability for tests). *)

val stop : t -> unit
(** Terminates the process (idempotent). *)

val parse_model : string -> model
(** Parses the text of a [(get-model)] reply (exposed for tests). *)

val options : string
(** The fixed option string used in the cache key. *)

val verdict_to_json : verdict -> Yojson.Safe.t
val verdict_of_json : Yojson.Safe.t -> verdict option
