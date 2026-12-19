type t = Ocaml | Melange

let of_string = function "ocaml" -> Some Ocaml | "melange" -> Some Melange | _ -> None
let to_string = function Ocaml -> "ocaml" | Melange -> "melange"
let current = ref Ocaml

(* [f] with [current] bound to [t], the previous value restored after: an entry point given the target
   explicitly (a refinement pass run after [Driver.analyse] returned) does not trust the global. *)
let with_target t f =
  let old = !current in
  current := t;
  Fun.protect ~finally:(fun () -> current := old) f

let int_range = function
  | Ocaml -> (-(1 lsl 62), (1 lsl 62) - 1)
  | Melange -> (-2147483648, 2147483647)
