(** The on-disk verdict cache (spec 06 §9): [$XDG_CACHE_HOME/nl/z3/<key>.json] (default
    [$HOME/.cache/nl/z3/]). Writes are atomic and failures are silent. *)

type key = string

val key : version:string -> script:string -> rlimit:int -> key
(** [SHA-256(Logic.canonical script ‖ detected z3 version ‖ options ‖ rlimit)], hex. *)

val dir : unit -> string

val lookup : key -> Yojson.Safe.t option
val store : key -> Yojson.Safe.t -> unit

val z3_version : string
val options : string
