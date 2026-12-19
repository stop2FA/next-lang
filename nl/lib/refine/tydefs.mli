(** Type definitions by path, for the refinement checker: the file's own declarations
    ({!Tast.file.typedefs}, recorded before any signature seals a module) over the prelude's
    ([list], [option], [result], and every type the prelude [.nli] files declare). *)

type t

val make : Tast.file -> t

val find : t -> string -> Tast.typedef option
(** By the type's path as {!Ty.path_to_string} prints it ([list], [Conn.conn]), the head of a
    {!Logic.sort} name. The file's declarations shadow the prelude's. *)

val sealed : t -> string -> bool
(** The type is abstract in a signature of the file: a module's or functor's [(sig .. (type (t a)) ..)]
    or the file's own sig, by full path. *)

val all : t -> Tast.typedef list
(** The file's declarations, then the prelude's. *)

val from_prelude : t -> Tast.typedef -> bool
(** The definition is the prelude's (physically), not a file type of the same spelling. *)

val prelude_defs : Tast.typedef list Lazy.t
(** The prelude's definitions, sorted, [list] first (forced by {!State.init}). *)
