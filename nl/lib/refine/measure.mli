(** The validity conditions of user measures (spec 06 §3), checked syntactically on the typed tree.
    A measure is [Tast.TMeasure]; its checks are
    + a first parameter, then n >= 0 extra parameters, each [int], [bool] or a declared non-GADT
      type, ground ("extra measure parameter `k` must be `int`, `bool` or a declared type"); with
      extras, a first parameter that is not a variant, record or list is "a measure's first
      parameter must be a variant, record or list" (and nothing else is reported);
    + the body is a single [match] on the first parameter;
    + inside an arm, a measure is applied to a pattern variable bound by that arm (so recursion is
      structural by construction); a parametric measure's extra arguments follow it: the measure
      being defined passes exactly its extra parameters, in order ("recursive application of `m`
      must pass its extra parameters unchanged"), another takes any term (checked by {!Lift.validate});
      the extra parameters are in scope in every arm;
    + the result sort is [int], [bool] or a declared (uninterpreted) type;
    + the parameter's type is a variant, a record or a list (06 §3 condition 1);
    + no arm reads a mutable field, by a record pattern or by [(. x f)] at any depth
      ("arm reads mutable field `f`", 06 §3.3, §7.6).
    {!Lift.validate} adds condition 3 proper: each arm body is a predicate-grammar term.
    Each violation is the error [refine/bad-measure]. *)

val validate : measures:string list list -> Tast.file -> Diag.t list
(** [measures]: the qualified names (module path @ [name]) declared as measures in the file (from the Ast); every typed fn of such a
    name is validated wherever it landed (a mutually recursive group is a [TFn]), and condition 3
    applies to the application of any of them. Every violation in the file, module and functor bodies
    included, in source order. *)

(** {2 Names in arm bodies}

    Shared with {!Lift}: an identifier in a measure arm resolves by binding, not by spelling. Besides
    the six checks above, [validate] reports, as [refine/bad-measure],
    - "arm calls `f`, which is not a measure" for an application whose head is not a declared
      measure or a prelude grammar function (a program fn, a pattern variable, the parameter, a
      lambda);
    - "measure name `len` is reserved for the prelude measure" for a top-level measure named [len],
      [alen] or [slen] (it would share the prelude's solver symbol). *)

val prelude_ops : string list
(** The predicate grammar's operators as prelude values ([+] ... [<=>]). *)

val transparent : string list
(** The logic-transparent prelude functions ([List.length] ... [Int.min]), as their dotted [ml]. *)

val values : string list -> Tast.top list -> string list list
(** [values mp tops]: every top-level fn, measure and val by qualified path (module path @ name). *)

type name = Local | Top of string list | Prelude | Unknown

val binding : locals:string list -> string list option -> string list -> string -> name
(** [binding ~locals def q m]: what the variable [q.m] (a {!Tast.Var}'s [path] and [ml]) denotes,
    read from Infer's resolution [def] (the Var's [def]: the top-level user value, positionally,
    opens included) — never re-resolved by spelling: [Top def]; else one of [locals] (unqualified);
    else a prelude grammar value ({!prelude_ops}, {!transparent}); else [Unknown]. *)

val head : names:string list list -> locals:string list -> string list option -> string list -> string -> [ `Measure of string list | `Prelude | `Other ]
(** An application head: a declared measure (qualified), a prelude grammar function ({!prelude_ops},
    {!transparent}), or anything else. *)

val hint : string -> Diag.fix
(** A hint-only fix with this title. *)

val show : Tast.expr -> string
(** An arm expression as written, for a message ("…" for a shape it does not print). *)
