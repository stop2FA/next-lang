(** The schema snapshot of a policy's [(schema FILE)]: JSON written by
    [nl-sql schema] from catalog reads and committed; the policy check reads it offline. Names are kept as the
    catalog spells them; {!find_table} and {!column} compare lowercased. A system-named constraint has no name
    ([None]) so the snapshot of a scratch database rebuilt from the same DDL is byte-stable. *)

type column = { cname : string; ctype : string; null : bool; identity : bool }
type key_kind = Pk | Unique | Unique_index
type key = { kname : string option; kind : key_kind; kcols : string list }
type fk = { fname : string option; fcols : string list; ftable : string; frefcols : string list }
type check = { chname : string option; definition : string }

type table = {
  tname : string;
  columns : column list;
  keys : key list;
  fks : fk list;
  checks : check list;
  triggers : string list;
}

type t = { dialect : string; tables : table list }

val of_string : string -> (t, string) result
(** [Error] names the first malformed member. *)

val to_string : t -> string
(** Deterministic pretty JSON ending in a newline: what [nl-sql schema] prints. *)

val find_table : t -> string -> table option
val column : table -> string -> column option

val key_on : table -> string list -> key option
(** A pk, unique or unique-index key whose columns are a subset of the given ones (a key on a subset of the
    [match] columns suffices). *)

val catalog_texts : string -> (string * string) list
(** [catalog_texts "mssql"]: (name, text) of the catalog reads, in order; [--dry-run] prints them. *)

val of_catalog : (string * (string * string option) list list) list -> (t, string) result
(** The snapshot from the rows of {!catalog_texts} (by name). *)
