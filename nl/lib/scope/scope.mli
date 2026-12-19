(** [nl scope]: a deterministic snapshot of the review surface of a set of nl files — what they import
    and shim, which SQL they build and run, where they connect, what reaches the network, where secrets
    are made and revealed, which global state they hold, which typestates they transition, which lints
    they silence, what they trust and how many tests they have.

    Keys: a FILE is lexically normalised (empty and [.] segments dropped, [..] kept, relative or
    absolute as given), deduplicated and sorted; a same-file declaration is [<file>:<modpath.name>]; an
    imported [.nli] item is [<nli path as resolved>:<item name as written>]; a prelude item is its bare
    nl name. Every list is sorted bytewise and deduplicated. Call sites are counted on the value's
    OCaml name over the expanded tree ([Trust.nodes]), so macro and deriver output counts.

    A file whose analysis has an error ([tast = None]) is listed in [files] and [untyped] and
    contributes nothing else. [state] and [network.shim_net_heuristic] are heuristics. *)

(** A snapshot. Every leaf is an int or a sorted string list at a fixed path ({!node}); the order of
    the categories and of fixed-key objects is the schema's. *)
type t

(** A snapshot's tree: a count, a sorted name list, or an object in key order. *)
type node = Count of int | Names of string list | Obj of (string * node) list

(** [snapshot ~target analyses]: each [(FILE, Driver.analyse ~target ~file:FILE src)] pair,
    in any order, duplicates (after normalisation) counted once. *)
val snapshot : target:Target.t -> (string * Driver.analysis) list -> t

val resolve : file:string -> string -> string
(** An imported .nli as the checker resolves it ([Nli.import_path]), lexically normalised. *)

val files : t -> string list
val untyped : t -> string list
val target : t -> Target.t

(** The categories after [untyped], in schema order: [imports], [sql], [connections], [network],
    [routes], [secrets], [state], [typestate], [allows], [trust], [tests]. [routes]:
    [names], the top-level and module vals bound to a [Route.make] application (file:NAME); [methods],
    their count by the method constructor at the call (fixed keys Get Head Post Put Patch Delete, 0
    allowed; a method that is not a constructor there is named but not counted). *)
val body : t -> (string * node) list

(** [{"scope":1,"files":[..],"target":"ocaml"|"melange","untyped":[..],<categories>}], keys in schema
    order; dynamic-key objects ([connections], [allows.names], [trust.provenance_items]) sorted with no
    zero entries; the trust keys the summary writes only when non-zero ([paid], [nli_catch], [sql_unchecked],
    [sql_hand], [sql_built_unproved], [sql_skipped]) absent at 0, in that order after [trust.provenance]; [imports.catch]
    (the imported items carrying any [(catch ..)] kind) always present, after [imports.paid]. *)
val to_json : t -> Yojson.Safe.t

(** {!to_json} on one line. *)
val to_string_json : t -> string

(** [untyped: a.nl, b.nl] first when non-empty, [files: ..], [target: ..], then one line per
    non-empty leaf: [<category>.<path>: n] for a count, [<category>.<path> name] per list element;
    zero counts and empty lists omitted. Every line ends in a newline. *)
val to_text : t -> string

(** A saved snapshot back ([--base]): [Error "not an nl scope snapshot (scope 1)"] for
    anything but a [{"scope":1,"files","target","untyped",..}] object of counts, string lists and
    objects of the schema's shape (the categories and fixed keys of the empty snapshot in order, the same
    node kind at every fixed path, dynamic objects of counts or of lists; a missing fixed key is refused,
    except the trust keys {!to_json} omits at 0, in that order when present, and the [principal] of a row
    that is not built;
    every name list, [files] and [untyped] strictly sorted, so distinct);
    with [target], [Error "was taken for target melange"] for one taken for
    another target.
    [of_json (to_json t) = Ok t]. *)
val of_json : ?target:Target.t -> Yojson.Safe.t -> (t, string) result

(** A delta between a base snapshot and the current one. *)
type change =
  | Counted of int * int  (** before, after (never equal) *)
  | Listed of string list * string list  (** added, removed (never both empty), sorted *)
  | Nested of (string * change) list  (** never empty *)

type d = {
  base_files : string list;
  now_files : string list;
  untyped_base : string list;
  untyped_now : string list;
  changes : (string * change) list;  (** the changed categories, in schema order *)
}

(** [delta ~base now]: every leaf compared at its path; a key absent on one side reads as 0 / [[]],
    so a file only in the base contributes to [removed] / [before] and a file only in [now] to
    [added] / [after]; an unchanged leaf, object or category is omitted. A fixed object's keys are
    both sides' keys merged in schema order ([trust.paid] only in the base and [trust.nli_catch] only
    now report both). Both snapshots are taken for one target (the CLI refuses another,
    {!of_json}). *)
val delta : base:t -> t -> d

(** [{"scope_delta":1,"base_files":[..],"files":[..],"untyped":{"base":[..],"now":[..]},<category>:..}]:
    a count leaf is [{"before":n,"after":m}], a list leaf [{"added":[..],"removed":[..]}]. *)
val delta_to_json : d -> Yojson.Safe.t

val delta_to_string_json : d -> string

(** [untyped: ..] first when now non-empty, [untyped.base: ..] when non-empty, [base_files: ..],
    [files: ..], then one line per change: [+ <path> name], [- <path> name], [  <path> n -> m]. *)
val delta_to_text : d -> string

(** [nl scope [--base BASE] FILE..]: BASE read (traced) and checked first, a usage error
    ([Tools.Usage]) for an unreadable, non-JSON, non-snapshot or other-target base; each FILE
    analysed once with the library defaults. All typed: the snapshot (or delta) alone in
    [opts.format], exit 0. Some untyped: the error diagnostics as [nl check] prints them (at most
    [max_diagnostics]), the snapshot (or delta), the summary line ([deterministic] drops
    [elapsed_ms]), exit {!Driver.exit_code} floored to 1: 1, or 4 for a resource limit such as
    [expand/limit] (10 §2). *)
val run : Driver.opts -> base:string option -> string list -> int
