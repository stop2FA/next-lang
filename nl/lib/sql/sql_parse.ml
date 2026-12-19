(* The DML-subset parser. The lexer mirrors Sql_text's skip classes (strings, quoted names, comments,
   dollar quotes, [go] lines) byte for byte, so the two lexers find the same placeholders, but its
   literal tokens keep their value and every token its span. *)

type dialect = Mssql | Pg
type span = int * int

type tok =
  | Word of string
  | Name of string
  | Param of string
  | Sys of string
  | Temp of string
  | Str of string
  | Num of string
  | Positional of string
  | Op of string
  | Go

type token = { tok : tok; span : span }

let is_digit c = c >= '0' && c <= '9'
let ident_start c = (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || c = '_' || c >= '\128'
let ident_char c = ident_start c || is_digit c || c = '$'
let param_start c = (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || c = '_'
let param_char c = param_start c || is_digit c || c = '.'
let blank c = c = ' ' || c = '\t' || c = '\r' || c = '\012'

(* the T-SQL operators split into these; Sql_text keeps a maximal run, whose first character is the same *)
let tsql_ops2 = [ "<>"; "<="; ">="; "!="; "!<"; "!>"; "+="; "-="; "*="; "/="; "%="; "&="; "|="; "^=" ]

let lex dialect s =
  let n = String.length s in
  let at i = if i < n then s.[i] else '\000' in
  let rec run p i = if i < n && p (at i) then run p (i + 1) else i in
  let out = ref [] in
  let emit tok i j = out := { tok; span = (i, j) } :: !out in
  (* a quoted run closed by [q], [qq] doubling; consumes to end of text when open *)
  let quoted q i =
    let b = Buffer.create 16 in
    let rec go i =
      if i >= n then i
      else if at i = q then if at (i + 1) = q then (Buffer.add_char b q; go (i + 2)) else i + 1
      else (Buffer.add_char b (at i); go (i + 1))
    in
    let j = go i in
    (Buffer.contents b, j)
  in
  let escaped i =
    let b = Buffer.create 16 in
    let rec go i =
      if i >= n then i
      else if at i = '\\' then (
        (match at (i + 1) with 'n' -> Buffer.add_char b '\n' | 't' -> Buffer.add_char b '\t' | c -> Buffer.add_char b c);
        go (i + 2))
      else if at i = '\'' then if at (i + 1) = '\'' then (Buffer.add_char b '\''; go (i + 2)) else i + 1
      else (Buffer.add_char b (at i); go (i + 1))
    in
    let j = go i in
    (Buffer.contents b, min j n)
  in
  let rec comment depth i =
    if i >= n then n
    else if at i = '*' && at (i + 1) = '/' then if depth = 1 then i + 2 else comment (depth - 1) (i + 2)
    else if at i = '/' && at (i + 1) = '*' then comment (depth + 1) (i + 2)
    else comment depth (i + 1)
  in
  let comment_start i = (at i = '-' && at (i + 1) = '-') || (at i = '/' && at (i + 1) = '*') in
  let line_alone i j =
    let rec back k = k < 0 || at k = '\n' || (blank (at k) && back (k - 1)) in
    let rec ahead k = k >= n || at k = '\n' || (at k = '-' && at (k + 1) = '-') || ((blank (at k) || is_digit (at k)) && ahead (k + 1)) in
    back (i - 1) && ahead j
  in
  let tsql_op_char c = String.contains "+-*/<>=~!%^&|" c in
  let pg_op_char c = String.contains "+-*/<>=~!@#%^&|`?" c in
  let rec pg_op i =
    if i >= n || not (pg_op_char (at i)) then i
    else if at i = '@' && param_start (at (i + 1)) then i
    else if comment_start i then i
    else pg_op (i + 1)
  in
  let rec closing tag i =
    let m = String.length tag in
    if i + m > n then n else if String.sub s i m = tag then i + m else closing tag (i + 1)
  in
  let param i =
    let j = run param_char (i + 1) in
    let j = if at j = '?' then j + 1 else j in
    emit (Param (String.sub s (i + 1) (j - i - 1))) i j;
    j
  in
  let rec tsql i =
    if i >= n then ()
    else
      let c = at i in
      if c = '\'' then (let v, j = quoted '\'' (i + 1) in emit (Str v) i j; tsql j)
      else if (c = 'n' || c = 'N') && at (i + 1) = '\'' then (let v, j = quoted '\'' (i + 2) in emit (Str v) i j; tsql j)
      else if c = '"' || c = '[' then (let v, j = quoted (if c = '"' then '"' else ']') (i + 1) in emit (Name v) i j; tsql j)
      else if c = '-' && at (i + 1) = '-' then tsql (run (fun c -> c <> '\n') i)
      else if c = '/' && at (i + 1) = '*' then tsql (comment 1 (i + 2))
      else if c = '@' && at (i + 1) = '@' then (
        let j = run ident_char (i + 2) in
        emit (Sys (String.lowercase_ascii (String.sub s (i + 2) (j - i - 2)))) i j;
        tsql j)
      else if c = '@' && param_start (at (i + 1)) then tsql (param i)
      else if c = '#' then (let j = run (fun c -> c = '#' || ident_char c) (i + 1) in emit (Temp (String.sub s i (j - i))) i j; tsql j)
      else if ident_start c || c = '$' then (
        let j = run ident_char (i + 1) in
        let w = String.lowercase_ascii (String.sub s i (j - i)) in
        if w = "go" && line_alone i j then (
          emit Go i j;
          tsql (run (fun c -> c <> '\n') j))
        else (emit (Word w) i j; tsql j))
      else if is_digit c then (let j = run (fun c -> ident_char c || c = '.') i in emit (Num (String.sub s i (j - i))) i j; tsql j)
      else if tsql_op_char c then (
        let two = if i + 1 < n then String.sub s i 2 else "" in
        if List.mem two tsql_ops2 then (emit (Op two) i (i + 2); tsql (i + 2))
        else (emit (Op (String.make 1 c)) i (i + 1); tsql (i + 1)))
      else if blank c || c = '\n' then tsql (i + 1)
      else (emit (Op (String.make 1 c)) i (i + 1); tsql (i + 1))
  in
  let rec pg i =
    if i >= n then ()
    else
      let c = at i in
      if c = '\'' then (let v, j = quoted '\'' (i + 1) in emit (Str v) i j; pg j)
      else if c = '"' then (let v, j = quoted '"' (i + 1) in emit (Name v) i j; pg j)
      else if (c = 'e' || c = 'E') && at (i + 1) = '\'' then (let v, j = escaped (i + 2) in emit (Str v) i j; pg j)
      else if c = '-' && at (i + 1) = '-' then pg (run (fun c -> c <> '\n') i)
      else if c = '/' && at (i + 1) = '*' then pg (comment 1 (i + 2))
      else if c = '@' && param_start (at (i + 1)) then pg (param i)
      else if c = '$' && is_digit (at (i + 1)) then (let j = run is_digit (i + 1) in emit (Positional (String.sub s i (j - i))) i j; pg j)
      else if c = '$' then (
        let j = if ident_start (at (i + 1)) then run (fun c -> c <> '$' && ident_char c) (i + 1) else i + 1 in
        if at j = '$' then (
          let tag = String.sub s i (j + 1 - i) in
          let k = closing tag (j + 1) in
          let m = String.length tag in
          let closed = k - m >= j + 1 && String.sub s (k - m) m = tag in
          let stop = if closed then k - m else n in
          emit (Str (String.sub s (j + 1) (max 0 (stop - j - 1)))) i k;
          pg k)
        else (emit (Op "$") i (i + 1); pg (i + 1)))
      else if ident_start c then (let j = run ident_char i in emit (Word (String.lowercase_ascii (String.sub s i (j - i)))) i j; pg j)
      else if is_digit c then (
        let num c = ident_char c || c = '.' in
        let rec digits i = if i < n && num (at i) && not ((at i = 'e' || at i = 'E') && at (i + 1) = '\'') then digits (i + 1) else i in
        let j = digits i in
        emit (Num (String.sub s i (j - i))) i j;
        pg j)
      else if pg_op_char c then (let j = pg_op (i + 1) in emit (Op (String.sub s i (j - i))) i j; pg j)
      else if blank c || c = '\n' then pg (i + 1)
      else if c = ':' && at (i + 1) = ':' then (emit (Op "::") i (i + 2); pg (i + 2))
      else (emit (Op (String.make 1 c)) i (i + 1); pg (i + 1))
  in
  (match dialect with Mssql -> tsql 0 | Pg -> pg 0);
  List.rev !out

(* Sql_text.tsql_heads: a head word ends a [declare] list and an [exec] argument list *)
let tsql_heads =
  [ "select"; "insert"; "update"; "delete"; "merge"; "with"; "declare"; "set"; "if"; "else"; "while"; "begin"; "end"; "exec"; "execute";
    "return"; "print"; "raiserror"; "throw"; "waitfor"; "goto"; "break"; "continue" ]

let tsql_locals toks =
  let add p acc = let p = String.lowercase_ascii p in if List.mem p acc then acc else acc @ [ p ] in
  let rec go decl d acc = function
    | [] -> acc
    | Word "declare" :: Param p :: rest -> go true 0 (add p acc) rest
    | Op "(" :: rest -> go decl (d + 1) acc rest
    | Op ")" :: rest -> go decl (d - 1) acc rest
    | Op "," :: Param p :: rest when decl && d = 0 -> go decl d (add p acc) rest
    | Op ";" :: rest -> go false d acc rest
    | Word w :: rest when d = 0 && List.mem w tsql_heads -> go false d acc rest
    | _ :: rest -> go decl d acc rest
  in
  go false 0 [] toks

let placeholders dialect s =
  let toks = lex dialect s in
  match dialect with
  | Pg -> List.filter_map (function { tok = Param p; span = i, j } -> Some (p, i, j) | _ -> None) toks
  | Mssql ->
      let locals = tsql_locals (List.map (fun t -> t.tok) toks) in
      let rec go exec acc = function
        | [] -> List.rev acc
        | { tok = Word ("exec" | "execute"); _ } :: rest -> go true acc rest
        | { tok = Word w; _ } :: rest when List.mem w tsql_heads -> go false acc rest
        | { tok = Op ";"; _ } :: rest -> go false acc rest
        | { tok = Param _; _ } :: { tok = Op o; _ } :: rest when exec && o <> "" && o.[0] = '=' -> go exec acc rest
        | { tok = Param p; span = i, j } :: rest when not (List.mem (String.lowercase_ascii p) locals) -> go exec ((p, i, j) :: acc) rest
        | _ :: rest -> go exec acc rest
      in
      go false [] toks

type lit = LStr of string | LNum of string

type e = { e : e_node; espan : span }

and e_node =
  | Col of string option * string
  | Prm of string
  | Sysv of string
  | Lit of lit
  | Null
  | Star of string option
  | Bin of string * e * e
  | Not of e
  | And of e * e
  | Or of e * e
  | Is_null of e * bool
  | In of e * e list * bool
  | In_q of e * q * bool
  | Exists of q
  | Like of e * e * bool
  | Between of e * e * e
  | Call of string * e list
  | Case of e option * (e * e) list * e option
  | Cast of e * string
  | Sub of q

and src =
  | Tbl of string * string option
  | Derived of q * string
  | Apply of string * e list * string option * string list

and join = { kind : string; src : src; on : e option }

and item = Assign of string * e | Expr of e * string option

and q = {
  ctes : (string * string list * q) list;
  distinct : bool;
  top : e option;
  items : item list;
  from : (src * join list) option;
  where : e option;
  group : e list;
  having : e option;
  order : e list;
  setop : (string * q) option;
  for_json : bool;
  marks : string list;
  qspan : span;
}

type output = { cols : e list; into : string option; into_cols : string list option }

type st = { st : st_node; sspan : span }

and st_node =
  | Declare of (string * string * e option) list
  | Declare_table of string * (string * string) list
  | Set of string * e
  | Set_option of string list
  | Select of q
  | Insert of string * string list option * [ `Values of e list list | `Query of q ] * output option
  | Update of string * (string * e) list * (src * join list) option * e option * output option
  | Delete of string * (src * join list) option * e option * output option
  | Merge of string * src * e * string list
  | If of e * st * st option
  | Block of st list
  | Try of st list * st list
  | Tx of string
  | Return of e option
  | Throw of e list
  | Exec of string option * string * (string option * e * bool) list  (* bool: the argument is marked output *)
  | Proc of string * (string * string * bool) list * st  (* bool: the formal is declared output *)
  | Unparsed of { head : string; reason : string }

exception Fail of string
exception Continues of string

(* ---------- the parser: one mutable cursor per [parse] call ---------- *)

(* marks: the tokens a query's parse drops: `all`, an aggregate's `distinct`, an
   `option (..)` hint, `asc`/`desc`, the `for json` options; the innermost query being parsed collects them *)
type cur = { toks : token array; mutable pos : int; d : dialect; text_len : int; mutable marks : string list }

let peek c = if c.pos < Array.length c.toks then Some c.toks.(c.pos).tok else None
let peek2 c = if c.pos + 1 < Array.length c.toks then Some c.toks.(c.pos + 1).tok else None
(* never past the end, so [stop] stays in bounds after a dangling else *)
let adv c = if c.pos < Array.length c.toks then c.pos <- c.pos + 1
let start c = if c.pos < Array.length c.toks then fst c.toks.(c.pos).span else c.text_len
let stop c = if c.pos > 0 then snd c.toks.(c.pos - 1).span else 0

let show = function
  | Word w -> w | Name n -> "[" ^ n ^ "]" | Param p -> "@" ^ p | Sys s -> "@@" ^ s | Temp t -> t | Str _ -> "a string"
  | Num n -> n | Positional p -> p | Op o -> o | Go -> "go"

let fail c m = raise (Fail (m ^ " at " ^ match peek c with Some t -> show t | None -> "end of text"))
let is_w c w = peek c = Some (Word w)
let is_o c o = peek c = Some (Op o)
let eat_w c w = if is_w c w then (adv c; true) else false
let eat_o c o = if is_o c o then (adv c; true) else false
let need_w c w = if not (eat_w c w) then fail c ("expected " ^ w)
let need_o c o = if not (eat_o c o) then fail c ("expected " ^ o)

let pg_only c what = if c.d = Pg then raise (Fail "postgres: not supported") else fail c what

let kw =
  [ "where"; "join"; "inner"; "left"; "right"; "full"; "cross"; "outer"; "on"; "group"; "order"; "having"; "option"; "for";
    "union"; "except"; "intersect"; "as"; "set"; "from"; "values"; "select"; "insert"; "update"; "delete"; "declare"; "if";
    "else"; "begin"; "end"; "exec"; "execute"; "return"; "throw"; "commit"; "rollback"; "output"; "with"; "when"; "then";
    "and"; "or"; "not"; "into"; "top"; "distinct"; "apply"; "while"; "merge"; "is"; "in"; "like"; "between"; "case";
    "null"; "exists"; "using"; "limit"; "offset"; "returning"; "goto"; "break"; "continue"; "go" ]

let ident c =
  match peek c with
  | Some (Word w) when not (List.mem w kw) -> adv c; w
  | Some (Name n) -> adv c; String.lowercase_ascii n
  | Some (Temp t) -> adv c; String.lowercase_ascii t
  | _ -> fail c "expected a name"

let rec dotted c =
  let a = ident c in
  if is_o c "." && (match peek2 c with Some (Word _ | Name _) -> true | _ -> false) then (adv c; a ^ "." ^ dotted c) else a

(* a statement head, collate or matched is never an implicit alias (`from t print 'x'`) *)
let not_alias w = List.mem w kw || List.mem w tsql_heads || List.mem w [ "collate"; "matched"; "commit"; "rollback"; "create"; "alter"; "drop"; "truncate"; "use" ]

let alias c =
  if eat_w c "as" then Some (match peek c with Some (Str s) -> adv c; s | _ -> ident c)
  else
    match peek c with
    | Some (Word w) when not (not_alias w) -> adv c; Some w
    | Some (Name n) -> adv c; Some (String.lowercase_ascii n)
    | Some (Str s) -> adv c; Some s
    | _ -> None

let tyname c =
  let t = dotted c in
  if eat_o c "(" then (
    let d = ref 0 and args = ref [] in
    while not (!d = 0 && is_o c ")") do
      if peek c = None then fail c "expected )";
      if is_o c "(" then incr d else if is_o c ")" then decr d;
      args := peek c :: !args;
      adv c
    done;
    adv c;
    (* a length, precision or scale is kept ("nvarchar(5)", "decimal(19,2)", "nvarchar(max)") *)
    let arg = function Some (Num n) -> Some n | Some (Word w) when String.lowercase_ascii w = "max" -> Some "max" | Some (Op ",") -> Some "," | _ -> None in
    let l = List.rev_map arg !args in
    if l <> [] && not (List.mem None l) then t ^ "(" ^ String.concat "" (List.map Option.get l) ^ ")" else t ^ "(..)")
  else t

let rec plist : 'a. cur -> (cur -> 'a) -> 'a list = fun c f -> let x = f c in if eat_o c "," then x :: plist c f else [ x ]

let mk c i e = { e; espan = (i, stop c) }
let cmp = [ "="; "<>"; "!="; "<"; ">"; "<="; ">="; "!<"; "!>" ]

let rec expr c = let i = start c in let l = conj c in if eat_w c "or" then mk c i (Or (l, expr c)) else l
and conj c = let i = start c in let l = neg c in if eat_w c "and" then mk c i (And (l, conj c)) else l
and neg c = let i = start c in if eat_w c "not" then mk c i (Not (neg c)) else pred c

and pred c =
  let i = start c in
  let l = add c in
  match peek c with
  | Some (Op o) when List.mem o cmp -> adv c; let r = add c in mk c i (Bin (o, l, r))
  | Some (Word "is") -> adv c; let n = eat_w c "not" in need_w c "null"; mk c i (Is_null (l, not n))
  | Some (Word "not") when (match peek2 c with Some (Word ("in" | "like" | "between")) -> true | _ -> false) -> adv c; post c i l true
  | Some (Word ("in" | "like" | "between")) -> post c i l false
  | Some (Word "ilike") -> pg_only c "ilike"
  | _ -> l

and post c i l negd =
  match peek c with
  | Some (Word "in") ->
      adv c; need_o c "(";
      if is_w c "select" || is_w c "with" then (let q = query c in need_o c ")"; mk c i (In_q (l, q, negd)))
      else (let es = plist c expr in need_o c ")"; mk c i (In (l, es, negd)))
  | Some (Word "like") ->
      adv c; let r = add c in
      if is_w c "escape" then pg_only c "escape";
      mk c i (Like (l, r, negd))
  | Some (Word "between") ->
      adv c; let a = add c in need_w c "and"; let b = add c in
      let e = mk c i (Between (l, a, b)) in if negd then mk c i (Not e) else e
  | _ -> fail c "expected in, like or between"

and add c = let i = start c in add_more c i (mul c)

(* left-associative: a - b - c is (a - b) - c *)
and add_more c i l =
  match peek c with
  | Some (Op ("+" | "-" | "&" | "|" | "^" as o)) -> adv c; let r = mul c in add_more c i (mk c i (Bin (o, l, r)))
  | Some (Op "||") -> pg_only c "||"
  | _ -> l

and mul c = let i = start c in mul_more c i (unary c)

and mul_more c i l =
  match peek c with
  | Some (Op ("*" | "/" | "%" as o)) -> adv c; let r = unary c in mul_more c i (mk c i (Bin (o, l, r)))
  | _ -> l

and unary c =
  let i = start c in
  if eat_o c "-" then (let x = unary c in mk c i (Bin ("-", { e = Lit (LNum "0"); espan = (i, i) }, x)))
  else if eat_o c "~" then (let x = unary c in mk c i (Call ("~", [ x ])))
  else
    let x = prim c in
    if is_o c "::" then pg_only c "::" else x

and fnargs c = if eat_o c ")" then [] else (let l = plist c fnarg in need_o c ")"; l)
and fnarg c = let i = start c in if eat_o c "*" then mk c i (Star None) else (if eat_w c "distinct" then c.marks <- "agg-distinct" :: c.marks; expr c)

and prim c =
  let i = start c in
  match peek c with
  | Some (Param p) -> adv c; mk c i (Prm (String.lowercase_ascii p))
  | Some (Sys s) -> adv c; mk c i (Sysv s)
  | Some (Str s) -> adv c; mk c i (Lit (LStr s))
  | Some (Num n) -> adv c; mk c i (Lit (LNum n))
  | Some (Positional _) -> fail c "positional placeholder"
  | Some (Word "null") -> adv c; mk c i Null
  | Some (Op "*") -> adv c; mk c i (Star None)
  | Some (Word "exists") -> adv c; need_o c "("; let q = query c in need_o c ")"; mk c i (Exists q)
  | Some (Word "case") ->
      adv c;
      let subj = if is_w c "when" then None else Some (expr c) in
      let rec arms () = if eat_w c "when" then (let k = expr c in need_w c "then"; let v = expr c in (k, v) :: arms ()) else [] in
      let a = arms () in
      if a = [] then fail c "expected when";
      let el = if eat_w c "else" then Some (expr c) else None in
      need_w c "end"; mk c i (Case (subj, a, el))
  | Some (Word ("cast" | "try_cast" as w)) when peek2 c = Some (Op "(") ->
      (* try_cast is NULL where the conversion fails: an opaque call, never the value *)
      adv c; need_o c "("; let x = expr c in need_w c "as"; let t = tyname c in need_o c ")";
      mk c i (if w = "cast" then Cast (x, t) else Call ("try_cast", [ x ]))
  | Some (Op "(") ->
      adv c;
      if is_w c "select" || is_w c "with" then (let q = query c in need_o c ")"; mk c i (Sub q))
      else (let x = expr c in need_o c ")"; x)
  | Some (Word _ | Name _) ->
      let a = ident c in
      if eat_o c "(" then call c i a
      else if is_o c "." then (
        adv c;
        if eat_o c "*" then mk c i (Star (Some a))
        else
          let b = ident c in
          if eat_o c "(" then call c i (a ^ "." ^ b)
          else if is_o c "." then (adv c; let col = ident c in mk c i (Col (Some (a ^ "." ^ b), col)))
          else mk c i (Col (Some a, b)))
      else mk c i (Col (None, a))
  | _ -> fail c "expected an expression"

and call c i f =
  let args = fnargs c in
  if is_w c "over" then raise (Fail "window function: not in the subset");
  if is_w c "within" then raise (Fail "within group: not in the subset");
  mk c i (Call (f, args))

and src c =
  if eat_o c "(" then (
    if not (is_w c "select" || is_w c "with") then fail c "expected a derived select";
    let q = query c in
    need_o c ")";
    match alias c with Some a -> Derived (q, a) | None -> fail c "a derived table needs an alias")
  else
    match peek c with
    | Some (Param p) -> adv c; Tbl ("@" ^ String.lowercase_ascii p, alias c)
    | _ ->
        let t = dotted c in
        if eat_o c "(" then (
          let args = fnargs c in
          let a = alias c in
          let cols = if a <> None && eat_o c "(" then (let l = plist c ident in need_o c ")"; l) else [] in
          Apply (t, args, a, cols))
        else Tbl (t, alias c)

and from_clause c =
  let s = src c in
  let rec joins () =
    let k =
      match peek c with
      | Some (Word "join") -> adv c; Some "inner"
      | Some (Word "inner") -> adv c; need_w c "join"; Some "inner"
      | Some (Word ("left" | "right" | "full" as k)) -> adv c; ignore (eat_w c "outer"); need_w c "join"; Some k
      | Some (Word "cross") -> adv c; if eat_w c "join" then Some "cross" else (need_w c "apply"; Some "cross-apply")
      | Some (Word "outer") -> adv c; need_w c "apply"; Some "outer-apply"
      | Some (Op ",") -> adv c; Some "cross"
      | _ -> None
    in
    match k with
    | None -> []
    | Some kind ->
        let s = src c in
        let on = if kind = "cross" || kind = "cross-apply" || kind = "outer-apply" then None else (need_w c "on"; Some (expr c)) in
        { kind; src = s; on } :: joins ()
  in
  (s, joins ())

and item c =
  match peek c, peek2 c with
  | Some (Param p), Some (Op "=") -> adv c; adv c; Assign (String.lowercase_ascii p, expr c)
  | Some (Param _), Some (Op ("+=" | "-=" | "*=" | "/=")) -> raise (Fail "compound assignment: not in the subset")
  | _ -> let e = expr c in Expr (e, alias c)

and ctes c =
  if eat_w c "with" then
    plist c (fun c ->
      let n = ident c in
      let cols = if eat_o c "(" then (let l = plist c ident in need_o c ")"; l) else [] in
      need_w c "as"; need_o c "(";
      if not (is_w c "select" || is_w c "with") then pg_only c "a data-modifying with";
      let q = query c in
      need_o c ")"; (n, cols, q))
  else []

and query c : q =
  let i = start c in
  let ctes = ctes c in
  need_w c "select";
  let m0 = c.marks in
  c.marks <- [];
  let distinct = eat_w c "distinct" in
  if eat_w c "all" then c.marks <- "select-all" :: c.marks;
  let top = if eat_w c "top" then Some (if eat_o c "(" then (let x = expr c in need_o c ")"; x) else prim c) else None in
  if is_w c "percent" || is_w c "with" then fail c "top modifier";
  let items = plist c item in
  if is_w c "into" then fail c "select into";
  let from = if eat_w c "from" then Some (from_clause c) else None in
  let where = if eat_w c "where" then Some (expr c) else None in
  let group = if eat_w c "group" then (need_w c "by"; plist c expr) else [] in
  let having = if eat_w c "having" then Some (expr c) else None in
  let order =
    if eat_w c "order" then (need_w c "by"; plist c (fun c -> let e = expr c in (if eat_w c "asc" then c.marks <- "order-asc" :: c.marks else if eat_w c "desc" then c.marks <- "order-desc" :: c.marks); e)) else []
  in
  if is_w c "offset" || is_w c "limit" || is_w c "fetch" then pg_only c "offset";
  let setop =
    match peek c with
    | Some (Word ("union" | "except" | "intersect" as o)) -> adv c; ignore (eat_w c "all"); Some (o, query c)
    | _ -> None
  in
  if eat_w c "option" then (
    need_o c "(";
    let d = ref 0 and inner = ref [] in
    while not (!d = 0 && is_o c ")") do
      if peek c = None then fail c "expected )";
      if is_o c "(" then incr d else if is_o c ")" then decr d;
      Option.iter (fun t -> inner := t :: !inner) (peek c);
      adv c
    done;
    adv c;
    (* only the hint `option (loop join)` is its own mark; any other is `option` *)
    c.marks <- (if List.rev !inner = [ Word "loop"; Word "join" ] then "option-loop-join" else "option") :: c.marks);
  let for_json =
    if eat_w c "for" then (
      if is_w c "xml" then raise (Fail "for xml: not in the subset");
      if is_w c "update" || is_w c "share" || is_w c "no" || is_w c "key" then pg_only c "for update";
      need_w c "json";
      if eat_w c "path" then c.marks <- "for-json-path" :: c.marks
      else if eat_w c "auto" then c.marks <- "for-json-auto" :: c.marks
      else fail c "expected path or auto";
      while eat_o c "," do
        c.marks <- ("for-json-" ^ ident c) :: c.marks;
        if eat_o c "(" then (ignore (expr c); need_o c ")")
      done;
      true)
    else false
  in
  let marks = List.sort_uniq compare c.marks in
  c.marks <- m0;
  { ctes; distinct; top; items; from; where; group; having; order; setop; for_json; marks; qspan = (i, stop c) }

(* ---------- statements ---------- *)

let stmt_heads = tsql_heads @ [ "commit"; "rollback"; "create"; "alter"; "drop"; "go"; "truncate"; "use" ]
let at_head c = match peek c with Some (Word w) -> List.mem w stmt_heads | Some Go -> true | None -> true | _ -> false
let stmt_end c = at_head c || is_o c ";" || is_w c "end"

let output c =
  if eat_w c "output" then (
    let cols = plist c (fun c -> let e = expr c in ignore (alias c); e) in
    let into =
      if eat_w c "into" then (
        let t = match peek c with Some (Param p) -> adv c; "@" ^ String.lowercase_ascii p | _ -> dotted c in
        let l = if eat_o c "(" then (let l = plist c ident in need_o c ")"; Some l) else None in
        Some (t, l))
      else None
    in
    Some { cols; into = Option.map fst into; into_cols = Option.join (Option.map snd into) })
  else None

let target c = match peek c with Some (Param p) -> adv c; "@" ^ String.lowercase_ascii p | _ -> dotted c

(* an update set item is [col = expr], [q.col = expr] (q checked against the update's
   sources by the caller) or [@v = expr]; a compound assignment (+= .. |=), a method call (col.write(..)), a deeper
   name (a UDT property, a three-part name) and [@v = col = expr] (which writes col) are refused, the statement
   unparsed. In T-SQL a set value is never a predicate, so a top-level comparison or boolean is the triple form. *)
let set_list c =
  plist c (fun c ->
    let col = match peek c with Some (Param p) -> adv c; "@" ^ String.lowercase_ascii p | _ -> dotted c in
    (match peek c with
     | Some (Op ("+=" | "-=" | "*=" | "/=" | "%=" | "&=" | "^=" | "|=")) -> raise (Fail "compound assignment: not in the subset")
     | Some (Op "(") -> raise (Fail "a method call in a set list: not in the subset")
     | _ -> ());
    if List.length (String.split_on_char '.' col) > 2 then raise (Fail "a set target of more than two parts: not in the subset");
    need_o c "=";
    let e = expr c in
    (match e.e with
     | Bin (o, _, _) when List.mem o cmp -> raise (Fail "set @v = col = expr (it writes col): not in the subset")
     | And _ | Or _ | Not _ | Is_null _ | In _ | In_q _ | Exists _ | Like _ | Between _ -> raise (Fail "a predicate as a set value: not in the subset")
     | _ -> ());
    (col, e))

let refuse w = raise (Fail (w ^ ": not in the subset"))

let coldef c =
  let n = ident c in
  let t = tyname c in
  let d = ref 0 in
  while not (!d = 0 && (is_o c "," || is_o c ")")) do
    if peek c = None then fail c "expected )";
    if is_o c "(" then incr d else if is_o c ")" then decr d;
    adv c
  done;
  (n, t)

let declare c =
  match peek c, peek2 c with
  | Some (Param p), Some (Word "table") -> adv c; adv c; need_o c "(";
      let cols = plist c coldef in need_o c ")"; Declare_table ("@" ^ String.lowercase_ascii p, cols)
  | Some (Param p), Some (Word "as") when (match c.pos + 2 < Array.length c.toks with true -> c.toks.(c.pos + 2).tok = Word "table" | false -> false) ->
      adv c; adv c; adv c; need_o c "(";
      let cols = plist c coldef in need_o c ")"; Declare_table ("@" ^ String.lowercase_ascii p, cols)
  | _ ->
      Declare
        (plist c (fun c ->
           match peek c with
           | Some (Param p) ->
               adv c; ignore (eat_w c "as");
               if is_w c "cursor" then refuse "cursor";
               if is_w c "table" then fail c "a table variable in a declare list";
               let t = tyname c in
               let init = if eat_o c "=" then Some (expr c) else None in
               (String.lowercase_ascii p, t, init)
           | _ -> fail c "expected @name"))

let tx c = ignore (eat_w c "tran" || eat_w c "transaction")

let rec stmt c : st =
  let i = start c in
  let node =
    match peek c with
    | Some (Word ("select" | "with")) -> (
        (* a data-modifying with is Postgres; ctes then select is T-SQL *)
        let q = query c in
        if is_w c "returning" then pg_only c "returning";
        Select q)
    | Some (Word "declare") -> adv c; declare c
    | Some (Word "set") -> (
        adv c;
        match peek c with
        | Some (Param p) ->
            adv c;
            (match peek c with Some (Op ("+=" | "-=" | "*=" | "/=" | "%=")) -> refuse "compound assignment +=" | _ -> ());
            need_o c "="; Set (String.lowercase_ascii p, expr c)
        | Some (Word _) ->
            let ws = ref [] in
            while (match peek c with Some (Word ("on" | "off")) -> false | Some (Word _) | Some (Op ",") -> true | _ -> false) do
              (match peek c with Some (Word w) -> ws := w :: !ws | _ -> ());
              adv c
            done;
            if not (eat_w c "on" || eat_w c "off") then fail c "expected on or off";
            Set_option (List.rev !ws)
        | _ -> fail c "expected @name or an option")
    | Some (Word "if") ->
        adv c;
        let k = expr c in
        let t = stmt c in
        let e = if eat_w c "else" then Some (stmt c) else None in
        If (k, t, e)
    | Some (Word "begin") ->
        adv c;
        if eat_w c "try" then (
          let a = stmts c in
          need_w c "end"; need_w c "try"; need_w c "begin"; need_w c "catch";
          let b = stmts c in
          need_w c "end"; need_w c "catch"; Try (a, b))
        else if is_w c "tran" || is_w c "transaction" then (tx c; Tx "begin")
        else (let b = stmts c in need_w c "end"; Block b)
    | Some (Word ("commit" | "rollback" as w)) -> adv c; tx c; Tx w
    | Some (Word "return") -> adv c; Return (if stmt_end c then None else Some (expr c))
    | Some (Word "throw") -> adv c; Throw (if stmt_end c then [] else plist c expr)
    | Some (Word "insert") ->
        adv c; ignore (eat_w c "into");
        let t = target c in
        let cols = if is_o c "(" then (adv c; let l = plist c ident in need_o c ")"; Some l) else None in
        let out = output c in
        let body =
          if eat_w c "values" then `Values (plist c (fun c -> need_o c "("; let l = plist c expr in need_o c ")"; l))
          else if is_w c "select" || is_w c "with" then `Query (query c)
          else if is_w c "exec" || is_w c "execute" then refuse "insert exec"
          else if is_w c "default" then refuse "default values"
          else fail c "expected values or select"
        in
        if is_w c "returning" || is_w c "on" then pg_only c "returning";
        Insert (t, cols, body, out)
    | Some (Word "update") ->
        adv c;
        if is_w c "top" then refuse "update top";
        let t = target c in
        need_w c "set";
        let sets = set_list c in
        let out = output c in
        let from = if eat_w c "from" then Some (from_clause c) else None in
        let where = if eat_w c "where" then Some (expr c) else None in
        if is_w c "returning" then pg_only c "returning";
        (* a qualified set target names the target or a source of the from; else it is a UDT property (refused) *)
        let names =
          let last n = let n = String.lowercase_ascii n in match String.rindex_opt n '.' with Some i -> String.sub n (i + 1) (String.length n - i - 1) | None -> n in
          let of_src = function Tbl (n, a) -> [ last n ] @ Option.to_list (Option.map String.lowercase_ascii a) | Derived (_, a) -> [ String.lowercase_ascii a ] | Apply (_, _, a, _) -> Option.to_list (Option.map String.lowercase_ascii a) in
          last t :: (match from with Some (s, js) -> List.concat_map of_src (s :: List.map (fun (j : join) -> j.src) js) | None -> [])
        in
        List.iter
          (fun (col, _) ->
            match String.split_on_char '.' (String.lowercase_ascii col) with
            | [ q; _ ] when not (List.mem q names) -> raise (Fail (Printf.sprintf "set %s: %s names no source (a UDT property?): not in the subset" col q))
            | _ -> ())
          sets;
        Update (t, sets, from, where, out)
    | Some (Word "delete") ->
        adv c;
        if is_w c "top" then refuse "delete top";
        ignore (eat_w c "from");
        let t = target c in
        let out = output c in
        let from = if eat_w c "from" then Some (from_clause c) else None in
        let where = if eat_w c "where" then Some (expr c) else None in
        if is_w c "returning" || is_w c "using" then pg_only c "returning";
        Delete (t, from, where, out)
    | Some (Word "merge") -> refuse "merge (not modelled)"
    | Some (Word ("exec" | "execute")) -> exec c
    | Some (Word ("create" | "alter")) when (match peek2 c with Some (Word ("procedure" | "proc")) -> true | _ -> false) -> create c
    | Some (Word "create") -> refuse "DDL"
    | Some (Word ("alter" | "drop" | "truncate" | "use")) -> refuse "DDL"
    | Some Go -> refuse "go"
    | Some (Word ("while" | "goto" | "break" | "continue" | "print" | "raiserror" | "waitfor" as w)) -> refuse w
    | Some t -> fail c ("statement head " ^ show t)
    | None -> fail c "statement"
  in
  let s = { st = node; sspan = (i, stop c) } in
  (* a statement ends at a terminator, never where its expression stops (`where a = @c collate x or 1 = 1`) *)
  if not (is_o c ";" || at_head c) then raise (Continues ("the statement continues at " ^ match peek c with Some t -> show t | None -> "end"));
  ignore (eat_o c ";");
  s

and stmts c =
  let rec go acc =
    match peek c with
    | None -> List.rev acc
    | Some (Word ("end" | "else")) -> List.rev acc
    | Some (Op ";") -> adv c; go acc
    | Some t ->
        let p0 = c.pos in
        let i = start c in
        (match stmt c with
        | s -> go (s :: acc)
        | exception Continues m ->
            (* the whole statement is refused, from where its parse stopped to the next terminator or head *)
            skip c;
            go ({ st = Unparsed { head = show t; reason = m }; sspan = (i, stop c) } :: acc)
        | exception Fail m ->
            c.pos <- p0;
            skip c;
            go ({ st = Unparsed { head = show t; reason = m }; sspan = (i, stop c) } :: acc))
  in
  go []

and exec c =
  adv c;
  if is_o c "(" || (match peek c with Some (Str _) -> true | _ -> false) then refuse "dynamic SQL";
  let r = match peek c, peek2 c with Some (Param p), Some (Op "=") -> adv c; adv c; Some (String.lowercase_ascii p) | _ -> None in
  (match peek c with Some (Param _) -> refuse "dynamic SQL" | _ -> ());
  let p = dotted c in
  let arg c =
    let a =
      match peek c, peek2 c with
      | Some (Param f), Some (Op "=") -> adv c; adv c; (Some (String.lowercase_ascii f), expr c)
      | _ -> (None, expr c)
    in
    let out = eat_w c "output" || eat_w c "out" in
    (fst a, snd a, out)
  in
  let args = if stmt_end c then [] else plist c arg in
  Exec (r, p, args)

and create c =
  adv c;
  ignore (eat_w c "procedure" || eat_w c "proc");
  let n = dotted c in
  let paren = eat_o c "(" in
  let ps =
    if is_w c "as" || is_o c ")" then []
    else
      plist c (fun c ->
        match peek c with
        | Some (Param p) ->
            adv c;
            let t = tyname c in
            ignore (eat_w c "readonly");
            if eat_o c "=" then ignore (expr c);
            let out = eat_w c "output" || eat_w c "out" in
            (String.lowercase_ascii p, t, out)
        | _ -> fail c "expected a procedure parameter")
  in
  if paren then need_o c ")";
  need_w c "as";
  let body =
    if is_w c "begin" && not (peek2 c = Some (Word "tran") || peek2 c = Some (Word "transaction") || peek2 c = Some (Word "try")) then stmt c
    else (let i = start c in let l = stmts c in { st = Block l; sspan = (i, stop c) })
  in
  Proc (n, ps, body)

(* the extent of an unparsed statement (no recovery inside it): a block to its matching [end], an [if]/[while] with
   its condition, body and [else], anything else to the next head at depth 0 *)
and skip c =
  let is_begin_block () = is_w c "begin" && not (peek2 c = Some (Word "tran") || peek2 c = Some (Word "transaction")) in
  let to_head () =
    let d = ref 0 and k = ref 0 in
    let continue_ () =
      match peek c with
      | None -> false
      | Some (Op "(") -> incr d; true
      | Some (Op ")") -> decr d; !d >= 0 || (d := 0; false)
      | Some (Word "case") -> incr k; true
      | Some (Word "end") when !k > 0 -> decr k; true
      | Some (Op ";") when !d <= 0 -> false
      | (Some (Word _) | Some Go) when !d <= 0 && !k = 0 && (at_head c || is_w c "end") -> false
      | _ -> true
    in
    while continue_ () do adv c done
  in
  if is_begin_block () then (
    adv c;
    let depth = ref 1 in
    while !depth > 0 && peek c <> None do
      if is_begin_block () || is_w c "case" then incr depth else if is_w c "end" then decr depth;
      adv c
    done;
    ignore (eat_w c "try" || eat_w c "catch");
    if is_w c "begin" && peek2 c = Some (Word "catch") then skip c)
  else if is_w c "merge" then (
    (* a merge carries update, insert and delete arms: refused whole, to its terminator *)
    while peek c <> None && not (is_o c ";") do adv c done)
  else if is_w c "if" || is_w c "while" then (
    adv c;
    to_head ();
    if peek c <> None && not (is_w c "end") then skip c;
    if eat_w c "else" then skip c)
  else (
    adv c;
    to_head ());
  ignore (eat_o c ";")

let parse d s =
  let c = { toks = Array.of_list (lex d s); pos = 0; d; text_len = String.length s; marks = [] } in
  let rec go acc =
    let l = stmts c in
    match peek c with
    | None -> acc @ l
    | Some t ->
        let i = start c in
        let p0 = c.pos in
        skip c;
        if c.pos = p0 then adv c;
        go (acc @ l @ [ { st = Unparsed { head = show t; reason = "a stray " ^ show t }; sspan = (i, stop c) } ])
  in
  go []

let rec unparsed sts =
  List.concat_map
    (fun s ->
      match s.st with
      | Unparsed { head; reason } -> [ (head, reason, s.sspan) ]
      | If (_, a, b) -> unparsed (a :: Option.to_list b)
      | Block l -> unparsed l
      | Try (a, b) -> unparsed (a @ b)
      | Proc (_, _, b) -> unparsed [ b ]
      | _ -> [])
    sts

(* ---------- a debugging s-expression view of a parse ---------- *)

let quote s =
  let b = Buffer.create (String.length s + 2) in
  Buffer.add_char b '\'';
  String.iter (fun ch -> if ch = '\'' then Buffer.add_string b "''" else Buffer.add_char b ch) s;
  Buffer.add_char b '\'';
  Buffer.contents b

let paren l = "(" ^ String.concat " " (List.filter (fun x -> x <> "") l) ^ ")"
let opt f = function Some x -> f x | None -> ""

let rec pe x =
  match x.e with
  | Col (None, c) -> c
  | Col (Some t, c) -> t ^ "." ^ c
  | Prm p -> "@" ^ p
  | Sysv s -> "@@" ^ s
  | Lit (LStr s) -> quote s
  | Lit (LNum n) -> n
  | Null -> "null"
  | Star None -> "*"
  | Star (Some t) -> t ^ ".*"
  | Bin (o, a, b) -> paren [ o; pe a; pe b ]
  | Not a -> paren [ "not"; pe a ]
  | And (a, b) -> paren [ "and"; pe a; pe b ]
  | Or (a, b) -> paren [ "or"; pe a; pe b ]
  | Is_null (a, true) -> paren [ "null?"; pe a ]
  | Is_null (a, false) -> paren [ "not-null?"; pe a ]
  | In (a, l, n) -> paren ((if n then "not-in" else "in") :: pe a :: List.map pe l)
  | In_q (a, q, n) -> paren [ (if n then "not-in" else "in"); pe a; pq q ]
  | Exists q -> paren [ "exists"; pq q ]
  | Like (a, b, n) -> paren [ (if n then "not-like" else "like"); pe a; pe b ]
  | Between (a, b, c) -> paren [ "between"; pe a; pe b; pe c ]
  | Call (f, l) -> paren (f :: List.map pe l)
  | Case (s, arms, el) ->
      paren
        ([ "case"; opt pe s ] @ List.map (fun (k, v) -> paren [ "when"; pe k; pe v ]) arms
        @ [ opt (fun e -> paren [ "else"; pe e ]) el ])
  | Cast (a, t) -> paren [ "cast"; pe a; t ]
  | Sub q -> paren [ "sub"; pq q ]

and psrc = function
  | Tbl (t, None) -> t
  | Tbl (t, Some a) -> paren [ t; a ]
  | Derived (q, a) -> paren [ "derived"; a; pq q ]
  | Apply (f, args, a, cols) ->
      paren [ f; opt Fun.id a; paren (List.map pe args); (if cols = [] then "" else paren cols) ]

and pfrom (s, js) =
  paren ("from" :: psrc s :: List.map (fun j -> paren [ j.kind; psrc j.src; opt pe j.on ]) js)

and pitem = function
  | Assign (v, x) -> paren [ ":="; "@" ^ v; pe x ]
  | Expr (x, None) -> pe x
  | Expr (x, Some a) -> paren [ "as"; pe x; a ]

and pq q =
  let list h = function [] -> "" | l -> paren (h :: List.map pe l) in
  paren
    [ "select";
      (if q.ctes = [] then ""
       else
         paren
           ("with"
           :: List.map (fun (n, cols, q) -> paren [ n; (if cols = [] then "" else paren cols); pq q ]) q.ctes));
      (if q.distinct then "distinct" else "");
      opt (fun t -> paren [ "top"; pe t ]) q.top;
      paren ("items" :: List.map pitem q.items);
      opt pfrom q.from;
      opt (fun w -> paren [ "where"; pe w ]) q.where;
      list "group" q.group;
      opt (fun h -> paren [ "having"; pe h ]) q.having;
      list "order" q.order;
      opt (fun (o, q) -> paren [ o; pq q ]) q.setop;
      (if q.for_json then "for-json" else "") ]

let pout = function
  | None -> ""
  | Some o -> paren [ "output"; paren (List.map pe o.cols); opt Fun.id o.into ]

let rec pst s =
  match s.st with
  | Declare l -> paren ("declare" :: List.map (fun (n, t, i) -> paren [ "@" ^ n; t; opt pe i ]) l)
  | Declare_table (n, cols) -> paren ("declare-table" :: n :: List.map (fun (c, t) -> paren [ c; t ]) cols)
  | Set (v, x) -> paren [ "set"; "@" ^ v; pe x ]
  | Set_option ws -> paren ("set-option" :: ws)
  | Select q -> pq q
  | Insert (t, cols, body, out) ->
      paren
        [ "insert"; t; opt paren cols;
          (match body with
          | `Values rows -> paren ("values" :: List.map (fun r -> paren (List.map pe r)) rows)
          | `Query q -> pq q);
          pout out ]
  | Update (t, sets, from, where, out) ->
      paren
        [ "update"; t; paren ("set" :: List.map (fun (c, x) -> paren [ c; pe x ]) sets); opt pfrom from;
          opt (fun w -> paren [ "where"; pe w ]) where; pout out ]
  | Delete (t, from, where, out) ->
      paren [ "delete"; t; opt pfrom from; opt (fun w -> paren [ "where"; pe w ]) where; pout out ]
  | Merge (t, src, on, arms) -> paren [ "merge"; t; psrc src; pe on; paren arms ]
  | If (k, a, b) -> paren [ "if"; pe k; pst a; opt pst b ]
  | Block l -> paren ("block" :: List.map pst l)
  | Try (a, b) -> paren [ "try"; paren (List.map pst a); paren (List.map pst b) ]
  | Tx w -> paren [ "tx"; w ]
  | Return e -> paren [ "return"; opt pe e ]
  | Throw l -> paren ("throw" :: List.map pe l)
  | Exec (r, p, args) ->
      paren
        ("exec" :: opt (fun r -> "@" ^ r) r :: p
        :: List.map (fun (f, x, out) -> let a = match f with Some f -> paren [ "@" ^ f; pe x ] | None -> pe x in if out then paren [ "output"; a ] else a) args)
  | Proc (n, ps, body) -> paren [ "proc"; n; paren (List.map (fun (p, t, out) -> paren ([ "@" ^ p; t ] @ if out then [ "output" ] else [])) ps); pst body ]
  | Unparsed { head; reason } -> paren [ "unparsed"; head; Printf.sprintf "%S" reason ]

let sexp sts = String.concat "" (List.map (fun s -> pst s ^ "\n") sts)
