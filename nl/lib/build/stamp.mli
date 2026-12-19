(* The stamp of a served tree written by `nl build`. *)
type t = {
  schema : int; nl : string; compiler : string; target : string; tools : (string * string) list;
  runtime_digest : string; entry : string; root : string; flags : string list;
  inputs : (string * Source.obs) list; source_digest : string; tree_digest : string }

(* the last [n] (default 60) bytes of a long path behind an ellipsis, for messages of at most 160 bytes *)
val clip : ?n:int -> string -> string

val stamp_name : string
val sum_name : string

val source_digest :
  compiler:string -> flags:string list -> tools:(string * string) list -> runtime_digest:string ->
  inputs:(string * Source.obs) list -> string

(* canonical: sorted keys, no whitespace, one line, no trailing newline *)
val to_json : t -> string
val of_json : string -> t option

(* "<hex>  <relpath>\n" per file except nl-build.json / nl-build.sum, sorted bytewise *)
val sum_lines : dir:string -> string
val tree_digest : sum:string -> string

type failure = No_stamp | Tree_modified of string | Compiler_changed | Stale of string

val check : dir:string -> compiler:string -> (t, failure) result
val diag : dir:string -> failure -> Diag.t
