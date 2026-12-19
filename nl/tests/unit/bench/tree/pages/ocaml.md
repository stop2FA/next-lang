# OCaml subset (one page). Standard OCaml 5 syntax, restricted:

- No objects, no classes, no exceptions (never `raise`, never `try`), no `ref`/mutable fields, no labelled/optional args, no polymorphic variants, no ppx.
- Errors are `result` values: `Ok v` / `Error "msg"`.
- Use `let rec` for recursion; `and` for mutual recursion.
- Stdlib only (List, String, Option, Result). Use `Result.bind` / `let*` from `Result` if you want monadic binding:  `let ( let* ) = Result.bind`
- Modules: `module M : sig ... end = struct ... end`.
- Type annotate every top-level function's parameters and return type.

Example:
  type 'a tree = Leaf | Node of 'a tree * 'a * 'a tree
  let rec size (t : 'a tree) : int =
    match t with
    | Leaf -> 0
    | Node (l, _, r) -> 1 + size l + size r
  let head_or (l : int list) (d : int) : int =
    match l with [] -> d | h :: _ -> h
  module Counter : sig
    type t
    val zero : t
    val incr : t -> t
    val get : t -> int
  end = struct
    type t = int
    let zero = 0
    let incr c = c + 1
    let get c = c
  end
