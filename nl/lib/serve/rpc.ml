(* JSON-RPC 2.0 line framing for [nl serve]. One request per line, one
   response per line; this module only decodes a line and renders response lines. *)

type id = Int of int | Str of string | Null
type request = { id : id option; meth : string; params : Yojson.Safe.t option }
type error = { code : int; message : string; data : Yojson.Safe.t option }

let parse_error = -32700
let invalid_request = -32600
let method_not_found = -32601
let invalid_params = -32602
let internal_error = -32603

let id_json = function Int n -> `Int n | Str s -> `String s | Null -> `Null

(* the id in [Error] is the response id: the request's valid id, else [Null] *)
let decode line : (request, id * error) result =
  let fail id code message = Error (id, { code; message; data = None }) in
  match Yojson.Safe.from_string line with
  | exception _ -> fail Null parse_error "parse error"
  | `Assoc fields -> (
      let id_field = List.assoc_opt "id" fields in
      let id =
        match id_field with
        | None -> Ok None
        | Some (`Int n) -> Ok (Some (Int n))
        | Some (`String s) -> Ok (Some (Str s))
        | Some `Null -> Ok (Some Null)
        | Some _ -> Error ()
      in
      match id with
      | Error () -> fail Null invalid_request "invalid request"
      | Ok id -> (
          let rid = Option.value id ~default:Null in
          match (List.assoc_opt "jsonrpc" fields, List.assoc_opt "method" fields) with
          | Some (`String "2.0"), Some (`String meth) -> Ok { id; meth; params = List.assoc_opt "params" fields }
          | _ -> fail rid invalid_request "invalid request"))
  | _ -> fail Null invalid_request "invalid request"

let result_line id bytes = Printf.sprintf {|{"jsonrpc":"2.0","id":%s,"result":%s}|} (Yojson.Safe.to_string (id_json id)) bytes

let error_line id (e : error) =
  let data = match e.data with None -> "" | Some d -> ",\"data\":" ^ Yojson.Safe.to_string d in
  Printf.sprintf {|{"jsonrpc":"2.0","id":%s,"error":{"code":%d,"message":%s%s}}|} (Yojson.Safe.to_string (id_json id)) e.code
    (Yojson.Safe.to_string (`String e.message))
    data
