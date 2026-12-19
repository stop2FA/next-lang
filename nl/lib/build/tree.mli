(* The served tree written by `nl build`. *)
type page = Default | Template of string
(* [project]: the dune project dir as given (None: <serve_dir>.build) *)
type args = {
  serve_dir : string; mount : string; page : page; assets : string option; tracked : bool; name : string;
  project : string option }

(* the resolved project dir, trailing slashes stripped *)
val project_dir : args -> string
(* the file nl writes into the project dir; a non-empty project dir without it is refused *)
val project_marker : string
val project_marker_text : string

val validate_args : args -> (unit, Diag.t) result
val runtime_digest : out:string -> string
(* the package directories under out/node_modules, sorted: what rt-<hash> holds and the import map keys *)
val packages : out:string -> string list
val import_map : mount:string -> r8:string -> packages:string list -> string
val page_html : args -> s8:string -> r8:string -> packages:string list -> (string, Diag.t) result
val assemble : args -> out:string -> stamp:(tree_digest:string -> Stamp.t) -> s8:string -> (unit, Diag.t) result

(* absolute, symlink-resolved on the longest existing prefix, no trailing slash *)
val norm : string -> string
(* [p] is [dir] or below it (both normalised) *)
val inside : dir:string -> string -> bool
val strip_slashes : string -> string
