(* SPDX-License-Identifier: MIT *)
(* The compiler's copy of the SQL lexer: the text of nl/rt/nl_rt.ml's [module Sql],
   from [type token] to [declare_params] (the T-SQL twin and the parameter types included), verbatim and at its
   indentation, because the nl library does not link nl_rt. Edit nl_rt.ml and copy;
   tests/unit/test_rt_inline.ml ("rt_inline: sql_text copy") checks that what follows this comment is
   the lexer entries' texts, separated by blank lines, and nothing else. Facts the checker relies on:
   a placeholder is [@] then [A-Za-z_][A-Za-z0-9_.]* then an optional [?]; an [@] followed by anything else
   is an operator character (in T-SQL: a placeholder, an [@@name] or a lone [@]). In [tsql_placeholders],
   `=-` lexes as one operator token, so the rule that skips an exec's named formal ([@name = ..], not a
   placeholder) tests the operator token's first character. In [tokens] and [tsql_tokens] an open quote,
   quoted name, dollar quote or block comment consumes to end of text; sql/migration-lex (Sql_migrate)
   depends on it. *)

  type token = Word of string | Quoted of string | Param of string * int * int | Positional of string | Op of string | Lit [@@warning "-37"]

  let is_digit c = c >= '0' && c <= '9'

  let ident_start c = (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || c = '_' || c >= '\128'

  let ident_char c = ident_start c || is_digit c || c = '$'

  let param_start c = (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || c = '_'

  let param_char c = param_start c || is_digit c || c = '.'

  let op_char c = Stdlib.String.contains "+-*/<>=~!@#%^&|`?" c

  let tokens s =
    let n = Stdlib.String.length s in
    let at i = if i < n then Stdlib.String.get s i else '\000' in
    let rec run p i = if i < n && p (at i) then run p (i + 1) else i in
    let rec quoted q i =
      if i >= n then n else if at i = q then if at (i + 1) = q then quoted q (i + 2) else i + 1 else quoted q (i + 1)
    in
    let rec escaped i =
      if i >= n then n
      else if at i = '\\' then escaped (i + 2)
      else if at i = '\'' then if at (i + 1) = '\'' then escaped (i + 2) else i + 1
      else escaped (i + 1)
    in
    let rec comment depth i =
      if i >= n then n
      else if at i = '*' && at (i + 1) = '/' then if depth = 1 then i + 2 else comment (depth - 1) (i + 2)
      else if at i = '/' && at (i + 1) = '*' then comment (depth + 1) (i + 2)
      else comment depth (i + 1)
    in
    let rec closing tag i =
      let m = Stdlib.String.length tag in
      if i + m > n then n else if Stdlib.String.sub s i m = tag then i + m else closing tag (i + 1)
    in
    let rec op i =
      if i >= n || not (op_char (at i)) then i
      else if at i = '@' && param_start (at (i + 1)) then i
      else if (at i = '-' && at (i + 1) = '-') || (at i = '/' && at (i + 1) = '*') then i
      else op (i + 1)
    in
    let rec go i acc =
      if i >= n then Stdlib.List.rev acc
      else
        let c = at i in
        if c = '\'' then go (quoted '\'' (i + 1)) (Lit :: acc)
        else if c = '"' then
          let j = quoted '"' (i + 1) in
          go j (Quoted (Stdlib.String.sub s i (j - i)) :: acc)
        else if (c = 'e' || c = 'E') && at (i + 1) = '\'' then go (escaped (i + 2)) (Lit :: acc)
        else if c = '-' && at (i + 1) = '-' then go (run (fun c -> c <> '\n') i) acc
        else if c = '/' && at (i + 1) = '*' then go (comment 1 (i + 2)) acc
        else if c = '@' && param_start (at (i + 1)) then
          let j = run param_char (i + 1) in
          let j = if at j = '?' then j + 1 else j in
          go j (Param (Stdlib.String.sub s (i + 1) (j - i - 1), i, j) :: acc)
        else if c = '$' && is_digit (at (i + 1)) then
          let j = run is_digit (i + 1) in
          go j (Positional (Stdlib.String.sub s i (j - i)) :: acc)
        else if c = '$' then
          let j = if ident_start (at (i + 1)) then run (fun c -> c <> '$' && ident_char c) (i + 1) else i + 1 in
          if at j = '$' then go (closing (Stdlib.String.sub s i (j + 1 - i)) (j + 1)) (Lit :: acc) else go (i + 1) (Op "$" :: acc)
        else if ident_start c then
          let j = run ident_char i in
          go j (Word (Stdlib.String.lowercase_ascii (Stdlib.String.sub s i (j - i))) :: acc)
        else if is_digit c then
          let num c = ident_char c || c = '.' in
          let rec digits i = if i < n && num (at i) && not ((at i = 'e' || at i = 'E') && at (i + 1) = '\'') then digits (i + 1) else i in
          go (digits i) (Lit :: acc)
        else if op_char c then
          let j = op (i + 1) in
          go j (Op (Stdlib.String.sub s i (j - i)) :: acc)
        else if c = ' ' || c = '\t' || c = '\n' || c = '\r' || c = '\012' then go (i + 1) acc
        else go (i + 1) (Op (Stdlib.String.make 1 c) :: acc)
    in
    go 0 []

  let placeholders s = Stdlib.List.filter_map (function Param (p, i, j) -> Some (p, i, j) | _ -> None) (tokens s)

  let rewrite s =
    let ps = placeholders s in
    let names = Stdlib.List.fold_left (fun acc (p, _, _) -> if Stdlib.List.mem p acc then acc else acc @ [ p ]) [] ps in
    let index p =
      let rec go k = function [] -> k | x :: t -> if x = p then k else go (k + 1) t in
      go 1 names
    in
    let b = Stdlib.Buffer.create (Stdlib.String.length s) in
    let last =
      Stdlib.List.fold_left
        (fun pos (p, i, j) ->
          Stdlib.Buffer.add_string b (Stdlib.String.sub s pos (i - pos));
          Stdlib.Buffer.add_string b ("$" ^ Stdlib.string_of_int (index p));
          j)
        0 ps
    in
    Stdlib.Buffer.add_string b (Stdlib.String.sub s last (Stdlib.String.length s - last));
    (Stdlib.Buffer.contents b, names)

  let has_dollar_positional s = Stdlib.List.exists (function Positional _ -> true | _ -> false) (tokens s)

  let first_positional s = Stdlib.List.find_map (function Positional p -> Some p | _ -> None) (tokens s)

  let write_keywords =
    [ "insert"; "update"; "delete"; "merge"; "truncate"; "create"; "alter"; "drop"; "grant"; "revoke"; "call"; "copy"; "lock";
      "vacuum"; "refresh"; "reindex"; "cluster"; "do" ]

  let write_keyword s =
    let rec go = function
      | [] -> None
      | Word "for" :: Word ("update" | "share") :: rest
      | Word "for" :: Word "no" :: Word "key" :: Word "update" :: rest
      | Word "for" :: Word "key" :: Word "share" :: rest ->
          go rest
      | Word w :: _ when Stdlib.List.mem w write_keywords -> Some w
      | _ :: rest -> go rest
    in
    go (tokens s)

  let like_params s =
    let rec operand acc = function
      | Param (p, _, _) :: rest -> more (if Stdlib.List.mem p acc then acc else p :: acc) rest
      | (Lit | Word _ | Quoted _) :: rest -> more acc rest
      | rest -> (acc, rest)
    and more acc = function
      | Op ":" :: Op ":" :: Word _ :: rest -> more acc rest
      | Op "||" :: rest -> operand acc rest
      | rest -> (acc, rest)
    in
    let rec go acc = function
      | [] -> Stdlib.List.rev acc
      | Word ("like" | "ilike") :: rest | Word "similar" :: Word "to" :: rest -> (
          match operand acc rest with
          | _, (Word "escape" :: _ as rest) -> go acc rest
          | acc, rest -> go acc rest)
      | _ :: rest -> go acc rest
    in
    go [] (tokens s)

  let read_head s =
    let rec unlock = function
      | Word "for" :: Word ("update" | "share") :: rest
      | Word "for" :: Word "no" :: Word "key" :: Word "update" :: rest
      | Word "for" :: Word "key" :: Word "share" :: rest ->
          unlock rest
      | t :: rest -> t :: unlock rest
      | [] -> []
    in
    let rec split d cur acc = function
      | [] -> Stdlib.List.rev (if cur = [] then acc else Stdlib.List.rev cur :: acc)
      | Op ";" :: rest when d = 0 -> split d [] (if cur = [] then acc else Stdlib.List.rev cur :: acc) rest
      | (Op "(" as t) :: rest -> split (d + 1) (t :: cur) acc rest
      | (Op ")" as t) :: rest -> split (d - 1) (t :: cur) acc rest
      | t :: rest -> split d (t :: cur) acc rest
    in
    let dml = function Word ("insert" | "update" | "delete" | "merge") -> true | _ -> false in
    let analyze = function Word ("analyze" | "analyse") -> true | _ -> false in
    let rec into d = function
      | [] -> false
      | Op "(" :: rest -> into (d + 1) rest
      | Op ")" :: rest -> into (d - 1) rest
      | Word "into" :: _ when d = 0 -> true
      | _ :: rest -> into d rest
    in
    let rec main d = function
      | [] -> []
      | Op "(" :: rest -> main (d + 1) rest
      | Op ")" :: rest -> main (d - 1) rest
      | Word ("select" | "values" | "table" | "insert" | "update" | "delete" | "merge") :: _ as t when d = 0 -> t
      | _ :: rest -> main d rest
    in
    let rec options = function [] | Op ")" :: _ -> [] | t :: rest -> t :: options rest in
    let read st =
      let st = unlock st in
      match st with
      | Word "explain" :: Op "(" :: rest -> not (Stdlib.List.exists analyze (options rest))
      | Word "explain" :: t :: _ -> not (analyze t)
      | Word ("select" | "values" | "table" | "show") :: _ -> not (Stdlib.List.exists dml st || into 0 st)
      | Word "with" :: rest -> (
          match main 0 rest with
          | Word ("select" | "values" | "table") :: _ as m -> not (Stdlib.List.exists dml st || into 0 m)
          | _ -> false)
      | _ -> false
    in
    match split 0 [] [] (tokens s) with [] -> false | sts -> Stdlib.List.for_all read sts

  let statement s =
    let name = function Word a | Quoted a -> Some a | _ -> None in
    let target = function
      | a :: Op "." :: b :: _ when name a <> None && name b <> None -> Some (Stdlib.Option.get (name a) ^ "." ^ Stdlib.Option.get (name b))
      | a :: _ -> name a
      | [] -> None
    in
    let rec go d cte = function
      | [] -> if cte then `Write None else `Other
      | Op "(" :: rest -> go (d + 1) cte rest
      | Op ")" :: rest -> go (d - 1) cte rest
      | Word "for" :: Word ("update" | "share") :: rest
      | Word "for" :: Word "no" :: Word "key" :: Word "update" :: rest
      | Word "for" :: Word "key" :: Word "share" :: rest ->
          go d cte rest
      | Word ("insert" | "update" | "delete" | "merge") :: rest when d > 0 -> go d true rest
      | Word "select" :: _ when d = 0 -> if cte then `Write None else `Other
      | Word w :: rest when d = 0 && Stdlib.List.mem w write_keywords -> (
          if cte then `Write None
          else
            match (w, rest) with
            | "insert", Word "into" :: t | "update", Word "only" :: t | "delete", Word "from" :: Word "only" :: t -> `Write (target t)
            | "update", t | "delete", Word "from" :: t -> `Write (target t)
            | _ -> `Write None)
      | _ :: rest -> go d cte rest
    in
    if read_head s then `Read else go 0 false (tokens s)

  let counted s =
    let rec group d = function
      | Op "(" :: rest -> group (d + 1) rest
      | Op ")" :: rest -> if d = 1 then Some rest else group (d - 1) rest
      | _ :: rest -> group d rest
      | [] -> None
    in
    let rec ctes = function
      | (Word _ | Quoted _) :: rest -> (
          let rest = match rest with Op "(" :: _ -> group 0 rest | _ -> Some rest in
          match rest with
          | Some (Word "as" :: rest) -> (
              let rest = match rest with Word "not" :: Word "materialized" :: r | Word "materialized" :: r -> r | r -> r in
              match rest with
              | Op "(" :: _ -> (
                  match group 0 rest with Some (Op "," :: rest) -> ctes rest | Some rest -> Some rest | None -> None)
              | _ -> None)
          | _ -> None)
      | _ -> None
    in
    let rec bare d = function
      | [] -> true
      | Op "(" :: rest -> bare (d + 1) rest
      | Op ")" :: rest -> bare (d - 1) rest
      | Word "returning" :: _ when d = 0 -> false
      | _ :: rest -> bare d rest
    in
    let head = function Word ("insert" | "update" | "delete" | "merge") :: rest -> bare 0 rest | _ -> false in
    match tokens s with
    | Word "with" :: rest -> (
        let rest = match rest with Word "recursive" :: r -> r | r -> r in
        match ctes rest with Some rest -> head rest | None -> false)
    | ts -> head ts

  type tsql_token = Tword of string | Tname of string | Tparam of string * int * int | Tsys of string | Ttemp of string | Tgo of int * int | Top of string | Tlit [@@warning "-37"]

  let tsql_tokens s =
    let n = Stdlib.String.length s in
    let at i = if i < n then Stdlib.String.get s i else '\000' in
    let rec run p i = if i < n && p (at i) then run p (i + 1) else i in
    let rec quoted q i =
      if i >= n then n else if at i = q then if at (i + 1) = q then quoted q (i + 2) else i + 1 else quoted q (i + 1)
    in
    let rec comment depth i =
      if i >= n then n
      else if at i = '*' && at (i + 1) = '/' then if depth = 1 then i + 2 else comment (depth - 1) (i + 2)
      else if at i = '/' && at (i + 1) = '*' then comment (depth + 1) (i + 2)
      else comment depth (i + 1)
    in
    let blank c = c = ' ' || c = '\t' || c = '\r' || c = '\012' in
    let line_alone i j =
      let rec back k = k < 0 || at k = '\n' || (blank (at k) && back (k - 1)) in
      let rec ahead k = k >= n || at k = '\n' || (at k = '-' && at (k + 1) = '-') || ((blank (at k) || is_digit (at k)) && ahead (k + 1)) in
      back (i - 1) && ahead j
    in
    let op_char c = Stdlib.String.contains "+-*/<>=~!%^&|" c in
    let rec op i =
      if i >= n || not (op_char (at i)) then i
      else if (at i = '-' && at (i + 1) = '-') || (at i = '/' && at (i + 1) = '*') then i
      else op (i + 1)
    in
    let rec go i acc =
      if i >= n then Stdlib.List.rev acc
      else
        let c = at i in
        if c = '\'' then go (quoted '\'' (i + 1)) (Tlit :: acc)
        else if (c = 'n' || c = 'N') && at (i + 1) = '\'' then go (quoted '\'' (i + 2)) (Tlit :: acc)
        else if c = '"' || c = '[' then
          let j = quoted (if c = '"' then '"' else ']') (i + 1) in
          go j (Tname (Stdlib.String.sub s i (j - i)) :: acc)
        else if c = '-' && at (i + 1) = '-' then go (run (fun c -> c <> '\n') i) acc
        else if c = '/' && at (i + 1) = '*' then go (comment 1 (i + 2)) acc
        else if c = '@' && at (i + 1) = '@' then
          let j = run ident_char (i + 2) in
          go j (Tsys (Stdlib.String.lowercase_ascii (Stdlib.String.sub s i (j - i))) :: acc)
        else if c = '@' && param_start (at (i + 1)) then
          let j = run param_char (i + 1) in
          let j = if at j = '?' then j + 1 else j in
          go j (Tparam (Stdlib.String.sub s (i + 1) (j - i - 1), i, j) :: acc)
        else if c = '#' then
          let j = run (fun c -> c = '#' || ident_char c) (i + 1) in
          go j (Ttemp (Stdlib.String.sub s i (j - i)) :: acc)
        else if ident_start c || c = '$' then
          let j = run ident_char (i + 1) in
          let w = Stdlib.String.lowercase_ascii (Stdlib.String.sub s i (j - i)) in
          if w = "go" && line_alone i j then
            let k = run blank j in
            let e = run is_digit k in
            let count = if e = k then 1 else Stdlib.Option.value (Stdlib.int_of_string_opt (Stdlib.String.sub s k (e - k))) ~default:0 in
            go (run (fun c -> c <> '\n') j) (Tgo (i, count) :: acc)
          else go j (Tword w :: acc)
        else if is_digit c then go (run (fun c -> ident_char c || c = '.') i) (Tlit :: acc)
        else if op_char c then
          let j = op (i + 1) in
          go j (Top (Stdlib.String.sub s i (j - i)) :: acc)
        else if blank c || c = '\n' then go (i + 1) acc
        else go (i + 1) (Top (Stdlib.String.make 1 c) :: acc)
    in
    go 0 []

  let tsql_heads =
    [ "select"; "insert"; "update"; "delete"; "merge"; "with"; "declare"; "set"; "if"; "else"; "while"; "begin"; "end"; "exec"; "execute";
      "return"; "print"; "raiserror"; "throw"; "waitfor"; "goto"; "break"; "continue" ]

  let tsql_keywords =
    [ "add"; "alter"; "backup"; "begin"; "break"; "bulk"; "checkpoint"; "close"; "commit"; "continue"; "create"; "dbcc"; "deallocate";
      "declare"; "delete"; "deny"; "drop"; "dump"; "end"; "exec"; "execute"; "fetch"; "goto"; "grant"; "if";
      "insert"; "kill"; "load"; "merge"; "open"; "print"; "raiserror"; "readtext"; "receive"; "reconfigure"; "restore"; "return"; "revert";
      "revoke"; "rollback"; "save"; "select"; "send"; "set"; "setuser"; "shutdown"; "throw"; "truncate"; "update"; "updatetext"; "use";
      "waitfor"; "while"; "with"; "writetext" ]

  let tsql_locals s =
    let add p acc =
      let p = Stdlib.String.lowercase_ascii p in
      if Stdlib.List.mem p acc then acc else acc @ [ p ]
    in
    let rec go decl d acc = function
      | [] -> acc
      | Tword "declare" :: Tparam (p, _, _) :: rest -> go true 0 (add p acc) rest
      | Top "(" :: rest -> go decl (d + 1) acc rest
      | Top ")" :: rest -> go decl (d - 1) acc rest
      | Top "," :: Tparam (p, _, _) :: rest when decl && d = 0 -> go decl d (add p acc) rest
      | Top ";" :: rest -> go false d acc rest
      | Tword w :: rest when d = 0 && Stdlib.List.mem w tsql_heads -> go false d acc rest
      | _ :: rest -> go decl d acc rest
    in
    go false 0 [] (tsql_tokens s)

  let tsql_placeholders s =
    let locals = tsql_locals s in
    let rec go exec acc = function
      | [] -> Stdlib.List.rev acc
      | Tword ("exec" | "execute") :: rest -> go true acc rest
      | Tword w :: rest when Stdlib.List.mem w tsql_heads -> go false acc rest
      | Top ";" :: rest -> go false acc rest
      | Tparam _ :: Top o :: rest when exec && Stdlib.String.length o > 0 && Stdlib.String.get o 0 = '=' -> go exec acc rest
      | Tparam (p, i, j) :: rest when not (Stdlib.List.mem (Stdlib.String.lowercase_ascii p) locals) -> go exec ((p, i, j) :: acc) rest
      | _ :: rest -> go exec acc rest
    in
    go false [] (tsql_tokens s)

  let tsql_rewrite s =
    let ps = tsql_placeholders s in
    let names = Stdlib.List.fold_left (fun acc (p, _, _) -> if Stdlib.List.mem p acc then acc else acc @ [ p ]) [] ps in
    let index p =
      let rec go k = function [] -> k | x :: t -> if x = p then k else go (k + 1) t in
      go 1 names
    in
    let b = Stdlib.Buffer.create (Stdlib.String.length s) in
    let last =
      Stdlib.List.fold_left
        (fun pos (p, i, j) ->
          Stdlib.Buffer.add_string b (Stdlib.String.sub s pos (i - pos));
          Stdlib.Buffer.add_string b ("@p" ^ Stdlib.string_of_int (index p));
          j)
        0 ps
    in
    Stdlib.Buffer.add_string b (Stdlib.String.sub s last (Stdlib.String.length s - last));
    (Stdlib.Buffer.contents b, names)

  let tsql_refusal s =
    let rec go = function
      | [] -> None
      | Ttemp _ :: _ -> Some "a `#temp` table is session state a pooled connection does not keep and describe cannot read: use a table variable"
      | Tgo _ :: _ -> Some "`GO` is a client batch separator, not T-SQL: one query is one batch"
      | Tword "set" :: rest -> (
          let rec options acc = function
            | Tword w :: Top "," :: more -> options (w :: acc) more
            | Tword w :: Tword ("on" | "off") :: _ -> Some (w :: acc)
            | _ -> None
          in
          match options [] rest with
          | Some ws when Stdlib.List.mem "nocount" ws -> Some "`set nocount` hides the row counts nl reads: remove it"
          | Some ws when Stdlib.List.mem "implicit_transactions" ws || Stdlib.List.mem "ansi_defaults" ws ->
              Some
                "`set implicit_transactions` or `set ansi_defaults` leaves later writes uncommitted on a pooled connection: use `Mssql.transaction`"
          | _ -> go rest)
      | Tword "begin" :: Tword ("tran" | "transaction" | "distributed") :: _
      | Tword "save" :: Tword ("tran" | "transaction") :: _
      | Tword ("commit" | "rollback") :: _ ->
          Some "transaction control (`begin tran`, `commit`, `rollback`) in a query text: use `Mssql.transaction`"
      | _ :: rest -> go rest
    in
    go (tsql_tokens s)

  let tsql_kind s =
    match tsql_refusal s with
    | Some r -> `Refused r
    | None -> (
        let ddl = ref false and batch = ref false and count = ref 0 and head = ref "" and main = ref "" in
        let setok = ref false and source = ref false and cases = ref 0 and offset = ref false in
        let statement w =
          offset := false;
          if !head <> "with" then count := !count + 1;
          head := w;
          main := w
        in
        let rec go d = function
          | [] -> ()
          | Top ";" :: rest ->
              head := "";
              offset := false;
              go d rest
          | Top "(" :: rest -> go (d + 1) rest
          | Top ")" :: rest -> go (d - 1) rest
          | Tword "case" :: rest ->
              cases := !cases + 1;
              go d rest
          | Tword "end" :: rest when !cases > 0 ->
              cases := !cases - 1;
              go d rest
          | Tword "else" :: rest when !cases > 0 -> go d rest
          | _ :: rest when d > 0 -> go d rest
          | Tword ("union" | "except" | "intersect") :: Tword "all" :: Tword "select" :: rest
          | Tword ("union" | "except" | "intersect") :: Tword "select" :: rest ->
              go d rest
          | Tword ("create" | "alter" | "drop" | "truncate" | "grant" | "revoke" | "deny") :: rest ->
              ddl := true;
              go d rest
          | Tword "with" :: rest when !head = "" ->
              count := !count + 1;
              head := "with";
              go d rest
          | Tword "into" :: rest when !head = "select" ->
              ddl := true;
              go d rest
          | Tword ("values" | "default") :: rest ->
              source := false;
              go d rest
          | Tword "select" :: rest when !head = "insert" && !source ->
              source := false;
              go d rest
          | Tword ("select" | "insert" | "update" | "delete" | "merge" as w) :: rest ->
              if w = "update" then setok := true;
              if w = "insert" then source := true;
              if !head <> "merge" then statement w;
              go d rest
          | Tword "set" :: rest when !setok ->
              setok := false;
              go d rest
          | Tword w :: rest when w <> "with" && Stdlib.List.mem w tsql_heads ->
              batch := true;
              count := !count + 1;
              head := w;
              go d rest
          | Tword "offset" :: rest ->
              offset := true;
              go d rest
          | Tword ("rows" | "row") :: Tword "fetch" :: rest when !offset -> go d rest
          | Tword ("enable" | "disable") :: Tword "trigger" :: rest | Tword ("move" | "get") :: Tword "conversation" :: rest ->
              batch := true;
              go d rest
          | Tword w :: rest when w <> "with" && Stdlib.List.mem w tsql_keywords ->
              batch := true;
              go d rest
          | _ :: rest ->
              if !head = "" then batch := true;
              go d rest
        in
        go 0 (tsql_tokens s);
        if !ddl then `Ddl
        else if !batch || !count <> 1 then `Batch
        else match !main with "select" -> `Read | "insert" | "update" | "delete" | "merge" -> `Write | _ -> `Batch)

  let tsql_counted s =
    let rec output d = function
      | [] -> false
      | Top "(" :: rest -> output (d + 1) rest
      | Top ")" :: rest -> output (d - 1) rest
      | Tword "output" :: _ when d = 0 -> true
      | _ :: rest -> output d rest
    in
    tsql_kind s = `Write && not (output 0 (tsql_tokens s))

  let tsql_read_batch ~many s =
    let refuse w =
      let rec cut k = if k > 0 && Stdlib.Char.code (Stdlib.String.get w k) land 0xC0 = 0x80 then cut (k - 1) else k in
      let w = if Stdlib.String.length w > 30 then Stdlib.String.sub w 0 (cut 30) ^ "..." else w in
      Some ("`" ^ (if many then "read-flat-query" else "read-batch-query") ^ "` holds declare, set @local, select, with, if/else, begin/end: `" ^ w ^ "` is refused")
    in
    let stops =
      [ "truncate"; "waitfor"; "while"; "goto"; "raiserror"; "print"; "return"; "throw"; "open"; "fetch"; "close"; "deallocate";
        "kill"; "dbcc"; "backup"; "restore"; "bulk"; "use"; "checkpoint"; "reconfigure"; "shutdown";
        "create"; "alter"; "drop"; "grant"; "revoke"; "deny"; "output" ]
    in
    let rec group d = function
      | Top "(" :: rest -> group (d + 1) rest
      | Top ")" :: rest -> if d <= 1 then rest else group (d - 1) rest
      | _ :: rest -> group d rest
      | [] -> []
    in
    let rec case_end d = function
      | Tword "case" :: rest -> case_end (d + 1) rest
      | Tword "end" :: rest -> if d <= 1 then rest else case_end (d - 1) rest
      | (Top "(" :: _) as ts -> case_end d (group 0 ts)
      | _ :: rest -> case_end d rest
      | [] -> []
    in
    let rec flat acc = function
      | [] -> Stdlib.List.rev acc
      | (Top "(" :: _) as ts -> flat (Tlit :: acc) (group 0 ts)
      | (Tword "case" :: _) as ts -> flat (Tlit :: acc) (case_end 0 ts)
      | t :: rest -> flat (t :: acc) rest
    in
    let boundary prev seen = function
      | Top ";" :: _ -> true
      | Tword "select" :: _ -> ( match prev with Some (Tword ("union" | "except" | "intersect" | "all")) -> false | _ -> true)
      | Tword "fetch" :: _ -> (
          match prev with Some (Tword ("rows" | "row")) when Stdlib.List.mem (Tword "offset") seen -> false | _ -> true)
      | Tword "with" :: Tlit :: _ -> false
      | Tword "with" :: Tword "ties" :: _ -> false
      | Tword ("enable" | "disable") :: Tword "trigger" :: _ | Tword ("move" | "get") :: Tword "conversation" :: _ -> true
      | Tword w :: _ -> Stdlib.List.mem w tsql_heads || Stdlib.List.mem w tsql_keywords || Stdlib.List.mem w stops
      | _ -> false
    in
    let rec until prev acc = function
      | ts when ts <> [] && boundary prev acc ts -> (Stdlib.List.rev acc, ts)
      | [] -> (Stdlib.List.rev acc, [])
      | t :: rest -> until (Some t) (t :: acc) rest
    in
    let assigns ts =
      let rec lead = function Tword ("distinct" | "all") :: r -> lead r | Tword "top" :: Tlit :: r -> lead r | r -> r in
      match lead ts with Tparam _ :: Top o :: _ -> Stdlib.String.contains o '=' | _ -> false
    in
    let rec bad_decl = function
      | Tparam _ :: Tword "as" :: Tword (("table" | "cursor") as w) :: _ | Tparam _ :: Tword (("table" | "cursor") as w) :: _ -> Some w
      | _ :: rest -> bad_decl rest
      | [] -> None
    in
    let retrievals = ref 0 and pending = ref false and blocks = ref [] in
    let rec go ts =
      let ctl = !pending || Stdlib.List.mem true !blocks in
      match ts with
      | [] -> None
      | Top ";" :: rest -> go rest
      | Tword "declare" :: rest -> (
          pending := false;
          let seg, rest = until None [] rest in
          match seg with
          | Tparam _ :: _ -> ( match bad_decl seg with Some w -> refuse w | None -> go rest)
          | _ -> if Stdlib.List.mem (Tword "cursor") seg then refuse "cursor" else refuse "declare")
      | Tword "set" :: rest -> (
          pending := false;
          match rest with
          | Tparam _ :: Top o :: _ when Stdlib.String.contains o '=' -> go (snd (until None [] rest))
          | Tword w :: _ -> refuse w
          | _ -> refuse "set")
      | Tword "select" :: rest ->
          pending := false;
          let seg, rest = until (Some (Tword "select")) [] rest in
          if Stdlib.List.mem (Tword "into") seg then refuse "into"
          else if assigns seg then go rest
          else if ctl && not many then Some "a retrieval `select` under `if`/`else` cannot be typed: move it out of the branch"
          else (
            retrievals := !retrievals + 1;
            go rest)
      | Tword "with" :: rest -> (
          match until None [] rest with _, (Tword "select" :: _ as rest) -> go rest | _ -> refuse "with")
      | Tword "if" :: rest ->
          let _, rest = until None [] rest in
          pending := true;
          go rest
      | Tword "else" :: rest ->
          pending := true;
          go rest
      | Tword "begin" :: Tword (("try" | "catch" | "dialog" | "conversation" | "distributed") as w) :: _ -> refuse w
      | Tword "begin" :: rest ->
          pending := false;
          blocks := ctl :: !blocks;
          go rest
      | Tword "end" :: Tword "conversation" :: _ -> refuse "conversation"
      | Tword "end" :: rest -> (
          match !blocks with
          | _ :: bs ->
              blocks := bs;
              go rest
          | [] -> refuse "end")
      | Tword w :: _ -> refuse w
      | Tname n :: _ -> refuse n
      | _ -> refuse "a statement that is not a keyword"
    in
    match go (flat [] (tsql_tokens s)) with
    | Some r -> Some r
    | None when many && !retrievals = 0 -> Some "`read-flat-query` needs at least one retrieval `select` (a select that sets no local)"
    | None when (not many) && !retrievals <> 1 -> Some "`read-batch-query` needs exactly one retrieval `select` (a select that sets no local)"
    | None -> None

  type int_width = I1 | I2 | I4 | I8 [@@warning "-37"]

  type float_width = F4 | F8 [@@warning "-37"]

  type sqltype =
    | Bit
    | Int of int_width
    | Float of float_width
    | Decimal of int * int
    | Nvarchar of int option
    | Varchar of int option
    | Guid
    | Date
    | Datetime2 of int
    | Datetimeoffset of int
    | Varbinary of int option
    | Unsupported of string
  [@@warning "-37"]

  let declare_params ps =
    let clip s =
      if Stdlib.String.length s <= 160 then s
      else
        let rec back i = if i > 0 && Stdlib.Char.code (Stdlib.String.get s i) land 0xC0 = 0x80 then back (i - 1) else i in
        Stdlib.String.sub s 0 (back 157) ^ "..."
    in
    let size = function None -> "max" | Some n -> Stdlib.string_of_int n in
    let decl = function
      | Bit -> Ok "bit"
      | Int I1 -> Ok "tinyint"
      | Int I2 -> Ok "smallint"
      | Int I4 -> Ok "int"
      | Int I8 -> Ok "bigint"
      | Float F4 -> Ok "real"
      | Float F8 -> Ok "float"
      | Decimal (p, s) -> Ok ("decimal(" ^ Stdlib.string_of_int p ^ "," ^ Stdlib.string_of_int s ^ ")")
      | Nvarchar n -> Ok ("nvarchar(" ^ size n ^ ")")
      | Varchar n -> Ok ("varchar(" ^ size n ^ ")")
      | Guid -> Ok "uniqueidentifier"
      | Date -> Ok "date"
      | Datetime2 n -> Ok ("datetime2(" ^ Stdlib.string_of_int n ^ ")")
      | Datetimeoffset n -> Ok ("datetimeoffset(" ^ Stdlib.string_of_int n ^ ")")
      | Varbinary n -> Ok ("varbinary(" ^ size n ^ ")")
      | Unsupported t -> Error t
    in
    let rec go k acc = function
      | [] -> Ok (Stdlib.String.concat "," (Stdlib.List.rev acc))
      | (name, t) :: rest -> (
          match decl t with
          | Ok d -> go (k + 1) (("@p" ^ Stdlib.string_of_int k ^ " " ^ d) :: acc) rest
          | Error u -> Error (clip ("parameter `" ^ name ^ "` has the type `" ^ u ^ "`, which has no SQL Server parameter type")))
    in
    go 1 [] ps
