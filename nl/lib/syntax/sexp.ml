type bracket = Paren | Square | Brace
type atom_kind = Ident | Int | Float | String | Char | Bool

(* [origin]: (macro name, call path) for nodes produced from a macro template; ignored by [equal]. *)
type t = {
  node : node; span : Loc.span; path : int list; mark : int option;
  origin : (string * int list) option;
}
and node = Atom of atom_kind * string | List of bracket * t list

type top = { form : t; broken : bool }

let rec equal a b =
  a.mark = b.mark
  &&
  match (a.node, b.node) with
  | Atom (k1, s1), Atom (k2, s2) -> k1 = k2 && String.equal s1 s2
  | List (b1, l1), List (b2, l2) ->
      b1 = b2 && List.compare_lengths l1 l2 = 0 && List.for_all2 equal l1 l2
  | _ -> false

(* Give [t] path [p] and every descendant its positional path under [p]. *)
let rec repath p t =
  let node =
    match t.node with
    | List (b, l) -> List (b, List.mapi (fun i c -> repath (p @ [ i ]) c) l)
    | a -> a
  in
  { t with path = p; node }

let is_unit t = match t.node with List (Paren, []) -> true | _ -> false
let ident_name t = match t.node with Atom (Ident, s) -> Some s | _ -> None
let is_hex c = (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f') || (c >= 'A' && c <= 'F')
let is_dec c = c >= '0' && c <= '9'
let hex_val c =
  match c with
  | '0' .. '9' -> Char.code c - 48
  | 'a' .. 'f' -> Char.code c - 87
  | _ -> Char.code c - 55

let int_value s =
  let n = String.length s in
  let b = if n > 0 && s.[0] = '-' then String.sub s 1 (n - 1) else s in
  let hex = String.length b > 2 && b.[0] = '0' && (b.[1] = 'x' || b.[1] = 'X') in
  let digits = if hex then String.sub b 2 (String.length b - 2) else b in
  let isd = if hex then is_hex else is_dec in
  let m = String.length digits in
  let ok =
    m > 0 && isd digits.[0] && isd digits.[m - 1]
    && String.for_all (fun c -> isd c || c = '_') digits
  in
  if ok then int_of_string_opt s else None

exception Bad

(* Decode one escape starting at s.[i] = '\\'; returns (next index, emit). *)
let decode_escape s i (emit_byte : char -> unit) (emit_uchar : Uchar.t -> unit) ~allow_u =
  let n = String.length s in
  if i + 1 >= n then raise Bad;
  match s.[i + 1] with
  | 'n' -> emit_byte '\n'; i + 2
  | 't' -> emit_byte '\t'; i + 2
  | 'r' -> emit_byte '\r'; i + 2
  | '\\' -> emit_byte '\\'; i + 2
  | '"' -> emit_byte '"'; i + 2
  | '\'' -> emit_byte '\''; i + 2
  | 'x' ->
      if i + 3 >= n || not (is_hex s.[i + 2] && is_hex s.[i + 3]) then raise Bad;
      emit_byte (Char.chr ((hex_val s.[i + 2] * 16) + hex_val s.[i + 3]));
      i + 4
  | 'u' when allow_u ->
      if i + 2 >= n || s.[i + 2] <> '{' then raise Bad;
      let j = ref (i + 3) and v = ref 0 in
      while !j < n && is_hex s.[!j] do
        v := (!v * 16) + hex_val s.[!j];
        if !v > 0x10FFFF then raise Bad;
        incr j
      done;
      if !j = i + 3 || !j >= n || s.[!j] <> '}' || not (Uchar.is_valid !v) then raise Bad;
      emit_uchar (Uchar.of_int !v);
      !j + 1
  | _ -> raise Bad

let string_value s =
  let n = String.length s in
  if n < 2 || s.[0] <> '"' || s.[n - 1] <> '"' then None
  else
    let b = Buffer.create n in
    let body = String.sub s 0 (n - 1) in
    try
      let i = ref 1 in
      while !i < n - 1 do
        (match s.[!i] with
        | '\\' ->
            i := decode_escape body !i (Buffer.add_char b) (Buffer.add_utf_8_uchar b) ~allow_u:true
        | '"' -> raise Bad
        | c -> Buffer.add_char b c; incr i)
      done;
      Some (Buffer.contents b)
    with Bad -> None

let char_value s =
  let n = String.length s in
  if n < 3 || s.[0] <> '\'' || s.[n - 1] <> '\'' then None
  else
    let body = String.sub s 0 (n - 1) in
    if s.[1] = '\\' then (
      let r = ref None in
      try
        let j = decode_escape body 1 (fun c -> r := Some c) (fun _ -> raise Bad) ~allow_u:false in
        if j = n - 1 then !r else None
      with Bad -> None)
    else if n = 3 && s.[1] <> '\'' && Char.code s.[1] < 128 then Some s.[1]
    else None

let bracket_chars = function Paren -> ('(', ')') | Square -> ('[', ']') | Brace -> ('{', '}')

let rec to_string t =
  match t.node with
  | Atom (Ident, s) -> ( match t.mark with Some n -> s ^ "#" ^ string_of_int n | None -> s)
  | Atom (_, s) -> s
  | List (br, l) ->
      let o, c = bracket_chars br in
      Printf.sprintf "%c%s%c" o (String.concat " " (List.map to_string l)) c
