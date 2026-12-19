(* A per-model environment file for `bench-agent --env-file MODEL=PATH`. The file holds a secret:
   nothing here prints a value. [parse] errors name only the path and a line number; the values go
   solely into the child's environment array. *)

type op = Set of string * string | Unset of string

let key_ok k =
  k <> ""
  && (match k.[0] with 'A' .. 'Z' | 'a' .. 'z' | '_' -> true | _ -> false)
  && String.for_all (function 'A' .. 'Z' | 'a' .. 'z' | '0' .. '9' | '_' -> true | _ -> false) k

let strip_cr l = if String.ends_with ~suffix:"\r" l then String.sub l 0 (String.length l - 1) else l

let ltrim s =
  let n = String.length s in
  let rec go i = if i < n && (s.[i] = ' ' || s.[i] = '\t') then go (i + 1) else i in
  let i = go 0 in
  String.sub s i (n - i)

let after_word w l =
  let n = String.length w in
  if String.length l > n && String.sub l 0 n = w && (l.[n] = ' ' || l.[n] = '\t') then Some (String.sub l n (String.length l - n))
  else None

let assign l =
  match String.index_opt l '=' with
  | Some i when key_ok (String.sub l 0 i) -> Some (Set (String.sub l 0 i, String.sub l (i + 1) (String.length l - i - 1)))
  | _ -> None

let line l =
  let l = strip_cr l in
  (* leading whitespace is ignored; the value keeps everything after the first '=' *)
  let rec skip i = if i < String.length l && (l.[i] = ' ' || l.[i] = '\t') then skip (i + 1) else i in
  let l = String.sub l (skip 0) (String.length l - skip 0) in
  let l = if String.trim l = "" then "" else l in
  if l = "" || l.[0] = '#' then Ok None
  else
    match after_word "unset" l with
    | Some k when key_ok (String.trim k) -> Ok (Some (Unset (String.trim k)))
    | Some _ -> Error ()
    | None -> (
        match after_word "export" l with
        | Some rest -> ( match assign (ltrim rest) with Some o -> Ok (Some o) | None -> Error ())
        | None -> ( match assign l with Some o -> Ok (Some o) | None -> Error ()))

let parse ~path text =
  let rec go n acc = function
    | [] -> Ok (List.rev acc)
    | l :: rest -> (
        match line l with
        | Ok None -> go (n + 1) acc rest
        | Ok (Some o) -> go (n + 1) (o :: acc) rest
        | Error () -> Error (Printf.sprintf "%s:%d: expected K=V, export K=V or unset K" path n))
  in
  go 1 [] (String.split_on_char '\n' text)

let key_of e = match String.index_opt e '=' with Some i -> String.sub e 0 i | None -> e

let apply ops env =
  let step env = function
    | Unset k -> List.filter (fun e -> key_of e <> k) env
    | Set (k, v) ->
        let e = k ^ "=" ^ v in
        if List.exists (fun x -> key_of x = k) env then
          let seen = ref false in
          List.filter_map
            (fun x ->
              if key_of x <> k then Some x
              else if !seen then None
              else (seen := true; Some e))
            env
        else env @ [ e ]
  in
  Array.of_list (List.fold_left step (Array.to_list env) ops)

let base_url ops =
  List.fold_left
    (fun acc -> function
      | Set ("ANTHROPIC_BASE_URL", v) -> Some v
      | Unset "ANTHROPIC_BASE_URL" -> None
      | _ -> acc)
    None ops

(* Over a file's foreign base URL the parent's Anthropic credentials must not travel: the claude CLI ranks
   ANTHROPIC_API_KEY above ANTHROPIC_AUTH_TOKEN, so an inherited key would go to that URL. Unset each one
   the file does not itself set. *)
let guarded ops =
  if base_url ops = None then ops
  else
    let drop = List.filter (fun k -> not (List.exists (function Set (k', _) -> k' = k | Unset _ -> false) ops)) [ "ANTHROPIC_API_KEY"; "ANTHROPIC_AUTH_TOKEN" ] in
    List.map (fun k -> Unset k) drop @ ops
