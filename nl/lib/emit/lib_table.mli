(** The prelude's library table: [nl/prelude/libraries.sexp] is one list of [(nl-name findlib-name)]
    entries (a library of both targets) and [(nl-name findlib-name ocaml|melange)]
    entries (a library of that target only), read with {!Reader.read_string}. *)

type lib = { nl : string; findlib : string; only : Target.t option }

val parse : string -> lib list
(** Raises [Failure "libraries.sexp: <reason>"] on anything but one list of 2- or 3-atom lists whose
    third atom is [ocaml] or [melange]. *)

val table : lib list Lazy.t
(** [parse] of the prelude's [libraries.sexp]; forcing it raises as [parse] does (prelude data). *)

val find : string -> lib option
(** The entry of an nl name. *)
