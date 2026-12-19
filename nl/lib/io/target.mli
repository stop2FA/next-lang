(* The emit target: native OCaml or Melange (JavaScript for a browser). *)

type t = Ocaml | Melange

val of_string : string -> t option  (* "ocaml" | "melange" *)
val to_string : t -> string

val current : t ref
(** The target of the file [Driver.analyse] is checking; [State.reset] restores [Ocaml]. *)

val with_target : t -> (unit -> 'a) -> 'a
(** [f ()] with [current] set to the target, the previous value restored afterwards. *)

val int_range : t -> int * int
(** The range of [int]: Ocaml 63-bit, Melange 32-bit. *)
