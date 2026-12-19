type t = Js.Json.t

type view =
  | Null
  | Bool of bool
  | Int of int
  | Float of float
  | String of string
  | List of t list
  | Assoc of (string * t) list

(* strict as the native walk: JSON.parse reads [1e400] as Infinity, which the native
   parser refuses; a tree holding a non-finite number is None on both targets *)
let rec finite (j : t) : bool =
  match Js.Json.classify j with
  | JSONNumber x -> Stdlib.Float.is_finite x
  | JSONArray a -> Array.for_all finite a
  | JSONObject d -> Array.for_all (fun (_, v) -> finite v) (Js.Dict.entries d)
  | JSONNull | JSONTrue | JSONFalse | JSONString _ -> true

(* the native json_opt refuses nesting deeper than 512 before it parses; here JSON.parse keeps the JS
   engine's own limit (a browser parses its own server's replies, not attacker bodies), so a tree nested deeper than
   512 may be Some here and None natively (11 §6) *)
let json_opt (s : string) : t option =
  match Js.Json.parseExn (Nl_rt_boundary.to_js s) with j -> if finite j then Some j else None | exception _ -> None

let view (j : t) : view =
  match Js.Json.classify j with
  | JSONNull -> Null
  | JSONTrue -> Bool true
  | JSONFalse -> Bool false
  | JSONNumber x -> if Stdlib.floor x = x && x >= -2147483648. && x <= 2147483647. then Int (int_of_float x) else Float x
  | JSONString s -> String (Nl_rt_boundary.of_js s)
  | JSONArray a -> List (Array.to_list a)
  | JSONObject d -> Assoc (Array.to_list (Array.map (fun (k, v) -> (Nl_rt_boundary.of_js k, v)) (Js.Dict.entries d)))

let member_opt (k : string) (l : (string * t) list) : t option = List.assoc_opt k l
let to_text (j : t) : string = Nl_rt_boundary.of_js (Js.Json.stringify j)

(* `Req.json-of-tree`: the tree written back through the core's Json_write, as natively (json_opt refused a tree with
   a non-finite number, so Json_write.float never aborts here; a number outside the browser's int range is written as a
   float) *)
let rec to_out (j : t) : string =
  match view j with
  | Null -> Nl_rt_core.Json_write.null
  | Bool b -> Nl_rt_core.Json_write.bool b
  | Int n -> Nl_rt_core.Json_write.int n
  | Float x -> Nl_rt_core.Json_write.float x
  | String s -> Nl_rt_core.Json_write.string s
  | List l -> Nl_rt_core.Json_write.array (List.map to_out l)
  | Assoc l -> Nl_rt_core.Json_write.obj (List.map (fun (k, v) -> (k, to_out v)) l)
