(** [Req.json] under melange: the browser's [JSON] over
    [Js.Json.t]; the view's strings and object keys are UTF-8 bytes (request text), through
    {!Nl_rt_boundary}. The constructors are the native [Nl_rt.Req_json.view]'s. *)

type t = Js.Json.t

type view =
  | Null
  | Bool of bool
  | Int of int
  | Float of float
  | String of string
  | List of t list
  | Assoc of (string * t) list

val json_opt : string -> t option
(** [JSON.parse (to_js s)]; [None] on any exception and on a tree holding a non-finite number ([1e400] parses
    as Infinity; the native parser refuses it too). Duplicate keys keep the last value, and integer-like keys come
    first (JS object order). *)

val view : t -> view
(** [Int] only for an integral number within -2^31 .. 2^31-1 (melange's int), else [Float]. *)

val member_opt : string -> (string * t) list -> t option

val to_text : t -> string
(** [of_js (JSON.stringify j)]. *)

val to_out : t -> string
(** [Req.json-of-tree]: the tree written back through [Nl_rt_core.Json_write]. *)
