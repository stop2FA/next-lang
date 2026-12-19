(** The target pass. A program is compiled for
    one target ({!Target.t}); the pass refuses, with [emit/target-unsupported], what has no faithful
    runtime under it:
    - under ocaml, a prelude item marked [(target melange)] (a val with that attribute, a type whose
      [ttarget] is melange);
    - under melange, a prelude item marked [(target ocaml)], and any prelude val, constructor or type of a
      module in {!melange_modules}.
    A symbol is refused wherever a file uses it: a reference, a node type, a fn parameter or result type,
    a [val] annotation, a type definition component. One diagnostic per message (a symbol, or the
    module or group it falls under) per top-level item, at its first occurrence; a node a deriver
    generated is skipped ({!derivers} covers it). Every message is at most 160 bytes. *)

val melange_modules : (string * string) list
(** The prelude modules refused under melange, each with its message. *)

val item_message : target:Target.t -> string -> string
(** The message for a prelude item (its dotted nl path) of the other target than [target]. Names are
    clipped to 60 bytes. *)

val refused_value : target:Target.t -> string list -> string -> Env.value_info -> string option
(** The message for the prelude val at a module path and name under [target], or [None]. *)

val deriver_message : string -> string
val require_message : target:Target.t -> string -> string

val check_file :
  target:Target.t -> site:(int list -> (string * int list) option) -> ?core:Ast.top list -> Tast.file -> Diag.t list
(** Sorted by [Diag.sort]. [site] is the Driver's expansion site (macro, call path) of a node path. [core]
    (default [[]]): the core program the file was typed from, for the written types the typed tree drops
    (lambda and letrec parameter and pattern annotations) and the site of [main]'s parameter.
    Also: [emit/target-main] for a top-level [main] whose single parameter is the other target's
    root ([Eio.env] under melange, [Ui.env] under ocaml), whose parameter type is then not reported
    again; under melange, [emit/target-int] for each integer literal outside {!Target.int_range}
    (expressions, patterns, contracts, the refinement predicates of written types, [(decreases ..)]),
    since a 32-bit solver context with such a literal is inconsistent; and a user [.nli]'s written
    types refused under the target, at its [(import ..)] form. *)

val derivers : target:Target.t -> span_of:(int list -> Loc.span option) -> Expand.step list -> Diag.t list
(** Under melange, one diagnostic per (clause path, deriver) for each [derive/<d>] step whose [d] is
    yojson, sexp, gen, sql-params, sql-row or sql-conflict, at [span_of step.path]; [] under ocaml. *)

val requires : target:Target.t -> Tast.file -> Diag.t list
(** For each [(require ..)] name whose {!Lib_table} entry is of the other target only, one diagnostic at
    its [(require ..)] form. An unknown name is left to emission ([emit/unknown-library]). *)
