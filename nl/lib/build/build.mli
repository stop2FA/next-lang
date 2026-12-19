(* nl build. Both print their result and return the exit code. *)

(* [name]: the --name flag as given (the library name, resolved, is [args.name]; the project dir is
   [args.project]) *)
val run : Driver.opts -> Tree.args -> name:string option -> file:string -> int
val check : Driver.opts -> dir:string -> int

(* [p] relative to [from] (both absolute, normalised): [..] segments outside it, "." for itself *)
val relative : from:string -> string -> string

(* `nl test`'s guard, defined in [Tree_guard] so that Tools can call it *)
val discover : cwd:string -> file:string -> string list
val guard : serve_dirs:string list -> serve_check:bool -> file:string -> Diag.t option
