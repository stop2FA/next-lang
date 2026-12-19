(** The regex pass: phase [regex], run by [Driver.analyse] after the route pass on every file that
    typed and {!mentions} [Regex.of-text] or [Regex.of-text-with]. It reads [Tast] and never rewrites it.

    At every application of [Regex.of-text] / [Regex.of-text-with] the pattern argument must be a string literal
    ([Lit (LString s)] after {!Sql_check.unwrap}; a [let]-bound literal, a parameter or a concatenation is not one),
    else [regex/non-literal] at the argument; [Regex.of-text] passed as a value, or [Regex.of-text-with] applied to
    fewer than two arguments, is [regex/non-literal] at the head. The flag list need not be a literal.
    A literal is pre-scanned ({!prescan}) and then parsed with [Re.Perl.re_result ~opts:[]]; a refusal is
    [regex/bad-pattern] at the literal, one per literal. Every message is under 160 bytes. *)

val mentions : Tast.file -> bool
(** Some root expression references the prelude value [Nl_rt_regex.of_text] or [Nl_rt_regex.of_text_with] (a
    reference, not only an application). *)

val check_file : Tast.file -> Diag.t list
(** Sorted by [Diag.sort]. *)

val prescan : string -> string option
(** The leftmost pre-scan refusal of a pattern (the empty pattern, a back-reference or octal escape, a [\x{] escape, lookaround,
    inline flags, a pattern comment, a non-ASCII byte or [\W] inside a bracket expression, a quantifier after a
    non-ASCII byte), walking the grammar of [Re.Perl]; [None] when the pre-scan finds nothing. *)

val pattern_error : string -> string option
(** {!prescan}, then the [Re.Perl] parser: the [regex/bad-pattern] message of a literal, [None] when it compiles. *)

val non_literal_message : string
val non_literal_hint : string
