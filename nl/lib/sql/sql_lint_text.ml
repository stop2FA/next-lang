(* The statement facts lint/sql-status-write and its generator twin sql/status-write read from a query
   text, over both lexers (Sql_text's [tokens] and [tsql_tokens]). Compiler-only: nothing here is an nl
   val, so it lives outside Sql_text, which holds only the lexer text copied verbatim from nl/rt/nl_rt.ml
   (see sql_text.ml's header). *)

type dialect = [ `Pg | `Mssql ]

(* one token stream for both lexers: a keyword-capable word (lowercased), a quoted name (unwrapped, lowercased), an
   operator, a parenthesis, a statement separator, anything else (a literal, a parameter) *)
type tok = W of string | Q of string | O of string | Open | Close | Semi | X

(* a doubled closer inside a quoted name is one character: [a]]b] is a]b *)
let unquote s =
  let n = String.length s in
  if n < 2 then s
  else
    let close = if s.[0] = '[' then ']' else s.[0] in
    let body = String.sub s 1 (if s.[n - 1] = close then n - 2 else n - 1) in
    let b = Buffer.create n in
    let m = String.length body in
    let rec go i =
      if i < m then (
        Buffer.add_char b body.[i];
        go (if body.[i] = close && i + 1 < m && body.[i + 1] = close then i + 2 else i + 1))
    in
    go 0;
    Buffer.contents b

let of_pg : Sql_text.token -> tok = function
  | Word w -> W w
  | Quoted q -> Q (String.lowercase_ascii (unquote q))
  | Op "(" -> Open
  | Op ")" -> Close
  | Op ";" -> Semi
  | Op o -> O o
  | Lit | Param _ | Positional _ -> X

let of_tsql : Sql_text.tsql_token -> tok = function
  | Tword w -> W w
  | Tname n -> Q (String.lowercase_ascii (unquote n))
  | Top "(" -> Open
  | Top ")" -> Close
  | Top ";" -> Semi
  | Tgo _ -> Semi
  | Top o -> O o
  | Tlit | Tparam _ | Tsys _ | Ttemp _ -> X

let toks (dialect : dialect) s =
  match dialect with `Pg -> List.map of_pg (Sql_text.tokens s) | `Mssql -> List.map of_tsql (Sql_text.tsql_tokens s)

(* the statements of a token stream, split at depth-0 separators *)
let statements ts =
  let rec go d cur acc = function
    | [] -> List.rev (if cur = [] then acc else List.rev cur :: acc)
    | Semi :: r when d = 0 -> go d [] (if cur = [] then acc else List.rev cur :: acc) r
    | (Open as t) :: r -> go (d + 1) (t :: cur) acc r
    | (Close as t) :: r -> go (max 0 (d - 1)) (t :: cur) acc r
    | t :: r -> go d (t :: cur) acc r
  in
  go 0 [] [] ts

(* the tokens after the first depth-0 word [start], up to the first depth-0 word of [stops] (exclusive); [None]
   when [start] is not there *)
let clause ?(keep = fun _ _ -> false) start stops ts =
  let rec find d = function
    | [] -> None
    | W w :: r when d = 0 && w = start -> Some r
    | Open :: r -> find (d + 1) r
    | Close :: r -> find (max 0 (d - 1)) r
    | _ :: r -> find d r
  in
  let rec take d acc = function
    | [] -> List.rev acc
    | W w :: _ when d = 0 && List.mem w stops && not (keep (match acc with p :: _ -> Some p | [] -> None) w) -> List.rev acc
    | (Open as t) :: r -> take (d + 1) (t :: acc) r
    | (Close as t) :: r -> take (max 0 (d - 1)) (t :: acc) r
    | t :: r -> take d (t :: acc) r
  in
  Option.map (take 0 []) (find 0 ts)

(* the statement after its depth-0 [update] when that is its first depth-0 DML or select word (a CTE body is
   inside parentheses; an insert's [on conflict do update] is an insert) *)
let update_body ts =
  let rec go d = function
    | [] -> None
    | W ("select" | "insert" | "delete" | "merge") :: _ when d = 0 -> None
    | W "update" :: r when d = 0 -> Some r
    | Open :: r -> go (d + 1) r
    | Close :: r -> go (max 0 (d - 1)) r
    | _ :: r -> go d r
  in
  go 0 ts

let name = function W w | Q w -> Some w | _ -> None

(* split at depth-0 commas *)
let items ts =
  let rec go d cur acc = function
    | [] -> List.rev (List.rev cur :: acc)
    | O "," :: r when d = 0 -> go d [] (List.rev cur :: acc) r
    | (Open as t) :: r -> go (d + 1) (t :: cur) acc r
    | (Close as t) :: r -> go (max 0 (d - 1)) (t :: cur) acc r
    | t :: r -> go d (t :: cur) acc r
  in
  go 0 [] [] ts

(* the last name of a dotted chain (t.status, [dbo].[t].[status]) *)
let last_name ts = List.fold_left (fun acc t -> match name t with Some n -> Some n | None -> acc) None ts

let assigns o = String.contains o '='

(* the columns a set list assigns: [a = 1], [t.a += 1], [(a, b) = (…)]; a value's [is [not] distinct from] does not
   end the list (the [from] after [distinct] is the operator's) *)
let set_columns body =
  let keep prev w = w = "from" && prev = Some (W "distinct") in
  match clause ~keep "set" [ "from"; "where"; "returning"; "output"; "option" ] body with
  | None -> []
  | Some ts ->
      List.concat_map
        (fun item ->
          match item with
          | Open :: r ->
              let rec inner d acc = function
                | [] | Close :: _ when d = 0 -> List.rev acc
                | [] -> List.rev acc
                | Open :: r -> inner (d + 1) acc r
                | Close :: r -> inner (d - 1) acc r
                | t :: r -> inner d (t :: acc) r
              in
              List.filter_map (fun part -> last_name part) (items (inner 0 [] r))
          | _ ->
              let rec lhs acc = function [] -> List.rev acc | O o :: _ when assigns o -> List.rev acc | t :: r -> lhs (t :: acc) r in
              Option.to_list (last_name (lhs [] item)))
        (items ts)

(* every name the where clause mentions outside a subquery (a parenthesised select or with) *)
let where_columns body =
  match clause "where" [ "returning"; "option"; "output" ] body with
  | None -> []
  | Some ts ->
      let rec skip d = function [] -> [] | Open :: r -> skip (d + 1) r | Close :: r -> if d = 0 then r else skip (d - 1) r | _ :: r -> skip d r in
      let rec go acc = function
        | [] -> List.rev acc
        | Open :: W ("select" | "with") :: r -> go acc (skip 0 r)
        | t :: r -> go (match name t with Some n -> n :: acc | None -> acc) r
      in
      go [] ts

let status_column c = c = "status" || String.ends_with ~suffix:"_status" c || String.ends_with ~suffix:"-status" c

let status_write (dialect : dialect) text =
  List.find_map
    (fun st ->
      match update_body st with
      | None -> None
      | Some body ->
          let wh = where_columns body in
          List.find_opt (fun c -> status_column c && not (List.mem c wh)) (set_columns body))
    (statements (toks dialect text))

(* at most [n] bytes, never splitting a UTF-8 sequence; a clipped string ends in an ellipsis *)
let clip n s =
  if String.length s <= n then s
  else
    let k = ref (max 0 (n - 3)) in
    while !k > 0 && Char.code s.[!k] land 0xC0 = 0x80 do decr k done;
    String.sub s 0 !k ^ "\xe2\x80\xa6"

(* the column's own name in both slots, each clipped to 30 bytes: 93 + 2 * 30 = 153 bytes at most *)
let status_write_message col =
  let c = clip 30 col in
  Printf.sprintf "`update` sets `%s` with no status precondition; add `where %s = …` and treat zero rows as stale" c c

let first_update dialect text = List.find_map update_body (statements (toks dialect text))
let set_columns_of dialect text = match first_update dialect text with Some b -> set_columns b | None -> []
let where_columns_of dialect text = match first_update dialect text with Some b -> where_columns b | None -> []
