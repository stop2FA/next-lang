(* [Nl_rt.Outcome], its own file so that ui.ml can name it; nl_rt.ml re-exports it with
   [module Outcome = Outcome]. The text is indented as a nested module body because the
   Rt_inline entries are copied from it verbatim. *)

  type ('a, 'e) t = Done of 'a | Refused of 'e | Unknown of 'e [@@warning "-37"]

  let map f = function Done a -> Done (f a) | Refused e -> Refused e | Unknown e -> Unknown e

  let bind o f = match o with Done a -> f a | Refused e -> Refused e | Unknown e -> Unknown e

  let to_result = function Done a -> Ok a | Refused e -> Error (`Refused e) | Unknown e -> Error (`Unknown e)
