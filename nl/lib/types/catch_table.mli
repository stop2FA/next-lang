(* The closed table of the OCaml exceptions a [(catch Tag…)] .nli value may name by tag. The single
   source: spec 11 §6 lists it and test_catch_table checks that the two agree. *)

type targets = Both | Ocaml  (* the emit targets the exception exists under *)

type entry = {
  tag : string;  (* the nl row tag, exactly as written ([Not-found] is not [Not_found]) *)
  payload : string list;  (* the nl base types of its payload, in order; [] for a nullary tag *)
  exn : string;  (* the OCaml exception path the pattern matches ([Stdlib.Not_found], [Eio.Io]) *)
  pattern : string;
      (* the OCaml pattern printed after [exception ]: Stdlib names qualified, an [as] binding
         parenthesised *)
  build : string option;  (* the payload expression over the pattern's variables; None: nullary *)
  library : string option;  (* the findlib library the pattern needs; None: Stdlib *)
  targets : targets;
  eio_sub : bool;  (* an [Eio.Io] sub-pattern: the emitter prints it before [Io] whatever the written order *)
}

val all : entry list
val find : string -> entry option

(* the table entry whose exception is [p], the catch-all one for [Eio.Io]: [p] as printed
   ([Stdlib.Not_found]) or canonical ([Not_found], {!Nli.canonical_ocaml_path} drops [Stdlib.]), or an
   alias ([Eio.Exn.Io], [UnixLabels.Unix_error]) *)
val of_exn : string -> entry option

(* the tags nl-emitted code and the runtime can raise; refused in a row of an item with an
   arrow-holding parameter (nli/catch-callback) *)
val callback_tags : string list

(* names that always propagate; refused as a bare tag or as a path tag's
   last component. [Finally_raised] (Fun) and [Multiple] (Eio.Exn) wrap another exception, an abort
   included *)
val propagating : string list
