(** The refined interop items and the boundaries [--runtime-checks] checks at
    the call (06 §8). A [val] item of a [.nli] file whose type holds a refinement is trusted: the
    refinement checker reads its type as the callee's signature ({!Vc}), the trust report counts it
    ({!Trust.nli_uses}), and its call is checked at run time, argument refinements before the call
    and the result refinement after it. Of the prelude's refined items only the bounds of
    [Array.get!]/[Array.set!] and the contracts of the Decimal vals (the parse, format and arithmetic
    vals and the [-of-yojson]/[-of-sexp] hooks of the five aliases) are checked: the others state
    facts about their own result ([List.length] is [len]), which an O(n) re-check would only
    restate. *)

type t = { params : (string option * Ast.ty) list; ret : Ast.ty; optional : bool list; bmp : string list }
(** [optional]: aligned with [params], the [(?x : T)] components; such an argument is an option
    and its refinement is on the payload. [bmp]: the module path of the [.nli]
    the item is written in ({!Env.refined.rmp}), where the unqualified alias names of its type
    resolve *)

val checked : string list
(** The checked prelude items, by qualified name: [Array.get!], [Array.set!] and the Decimal vals
    named above. *)

val refined : Tast.file -> Env.refined list
(** The refined [.nli] vals a file sees: the prelude's ({!Env.refined_prelude}), then its imports'
    ({!Tast.file.nli_refined}). *)

val checks : Tast.file -> (string * t) list
(** The file's checked boundaries by OCaml name: the {!checked} prelude items and every refined
    arrow [val] of its imported [.nli] files. *)

val lookup : (string * t) list -> string -> t option
(** By the callee's OCaml name as typed code spells it (its {!Env.refined.rml}), in {!checks}. *)

val prelude_checks : (string * t) list Lazy.t
(** The {!checked} prelude items' boundaries (forced by {!State.init}). *)
