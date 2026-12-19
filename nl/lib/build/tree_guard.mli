(* `nl test` refuses a stale served tree: one named with --serve-dir, or one discovered for the file. *)

(* The directories (names relative to [cwd], "." first, then the immediate subdirectories of [cwd] that are
   not symlinks, sorted bytewise; nothing deeper) holding an nl-build.json whose inputs list [file] by
   realpath. [file] is resolved against the process cwd. An unreadable or invalid stamp is not a candidate. *)
val discover : cwd:string -> file:string -> string list

(* None when [serve_check] is false; else the explicit [serve_dirs] (checked whatever their inputs) and the
   trees discovered from the process cwd, sorted bytewise and deduplicated by realpath, are checked in
   order; the first failure is its build/* diagnostic. *)
val guard : serve_dirs:string list -> serve_check:bool -> file:string -> Diag.t option
