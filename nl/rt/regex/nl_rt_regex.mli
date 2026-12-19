(** The [Regex] prelude module's runtime: Perl-syntax patterns and combinators over
    re 1.14, ocaml target only. Only re's non-raising entry points are bound, never with [pos]/[len]; every function
    here is total, and the three impossible paths ([of_text], [matched], [span]) abort through {!Nl_rt.abort}.
    Matching is over bytes and linear in the input (re builds a DFA lazily, no backtracking). *)

type t = { re : Re.t; c : Re.re }
(** A pattern: [re] is the uncompiled form the combinators build on, [c] the compiled automaton, built eagerly at
    construction (never a [Lazy.t]: forcing one from two domains raises). Sendable: re 1.14 guards its lazily grown
    state table with a mutex. The state table has no cap. *)

type m = Re.Group.t
(** A match: the matched substring and its groups; immutable. *)

type flag = Caseless | Multiline | Dotall | Ungreedy

type piece = Text of string | Delim of m

val of_text : string -> t
(** Parses a Perl pattern with no options. The compiler parsed the same literal at check time, so a refusal here is
    impossible for emitted code; it aborts ["Regex.of-text: pattern refused at run time: <pattern>"]. *)

val of_text_with : flag list -> string -> t
(** {!of_text} with flags mapped to re's [`Caseless `Multiline `Dotall `Ungreedy]. *)

val lit : string -> t
(** Matches its text byte for byte ([Re.str]). *)

val seq : t list -> t
(** Concatenation; [seq []] matches the empty string ([Re.epsilon]). *)

val alt : t list -> t
(** Alternation; [alt []] matches nothing ([Re.empty]). *)

val anything : t
(** Any run of bytes, newline included ([Re.rep Re.any]). *)

val group : t -> t
(** A capturing group around [t]. *)

val matches : t -> string -> bool
val find_opt : t -> string -> m option
(** The leftmost match. *)

val find_all : t -> string -> m list
(** All non-overlapping matches, left to right; an empty match directly after a non-empty one is skipped (re). *)

val matched : m -> string
(** Group 0; aborts ["Regex.matched: group 0 missing"] on the impossible missing case. *)

val group_opt : m -> int -> string option
(** [None] for an index below 0, at or above the group count, or for a group that did not take part in the match. *)

val span : m -> int * int
(** Start and stop byte offsets of group 0; [0 <= start <= stop]. Aborts on the impossible missing case. *)

val replace : t -> (m -> string) -> string -> string
val replace_first : t -> (m -> string) -> string -> string

val replace_text : t -> string -> string -> string
(** [replace_text r by s]: every match replaced by [by], inserted literally. *)

val split : t -> string -> string list
(** [Re.split]: empty leading and trailing pieces dropped, empty middle pieces kept. *)

val split_full : t -> string -> piece list
