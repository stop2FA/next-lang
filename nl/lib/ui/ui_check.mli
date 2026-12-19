(** The Ui name pass: a post-typing pass like [Sql_check]. At each
    application of [Ui.el] the tag must be a string literal in the element list ([ui/tag-name]); at
    each [Ui.attr] the name must be a literal in the attribute list or start with [aria-] and name something after it, and at each
    [Ui.data] a literal matching [[a-z][a-z0-9-]*] ([ui/attr-name]). A bare reference is non-literal;
    a partial application is checked by its first argument. The lists are [ui_lists.sexp], embedded.
    Errors only, phase [ui]; every message is at most 160 bytes. *)

val mentions : Tast.file -> bool
(** the file references a prelude [Nl_rt.Ui.] value *)

val check_file : Tast.file -> Diag.t list
(** Sorted by [Diag.sort]. *)

val tags : string list
val attributes : string list
val refused : (string * string) list
(** the parsed lists: element names, plain attribute names, refused attribute names with reasons *)
