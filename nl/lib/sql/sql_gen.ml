(* nl sql-gen: the describe JSON of nl-sql describe to one module per query, <lowerCamel>.nli
   (the checker's view) and <lowerCamel>.ml (the OCaml over Nl_rt.Sql, Nl_rt.Time and Nl_rt.Decimal only). Pure but
   for the files [run] writes. The .ml expands the encoders and decoders the derivers would produce (Derive_sql):
   the same Nl_rt.Sql functions and hooks, the same decode errors in declared column order. *)

(* ---- describe JSON ---- *)

(* an MSSQL document carries each type's base name plus its precision, scale and maxlen (-1: max);
   a Postgres one its typname alone (and a column's typmod) *)
type size = { precision : int; scale : int; maxlen : int }
type param = { pname : string; ptypname : string; psize : size option }
type column = { cname : string; ctypname : string; notnull : bool; modifier : int; csize : size option }

(* a describe conflict entry, either a bare name or {name, kind, columns} *)
type conflict = { con_name : string; con_kind : string option; con_columns : string list }

type query = {
  dialect : [ `Pg | `Mssql ];
  file : string;
  name : string option;
  text : string;
  write : bool;
  batch : bool;  (* an MSSQL batch-query (write semantics); never under Postgres *)
  target : string option;
  params : param list;
  columns : column list option;
  conflicts : conflict list;
  join_nullable : string list;  (* the columns nl-sql describe made nullable for an outer join *)
}

type describe = { describe_at : string; queries : query list }

exception Bad of string

let parse (j : Yojson.Safe.t) : (describe, string) result =
  let field k = function `Assoc l -> List.assoc_opt k l | _ -> raise (Bad "not an object") in
  let str k j = match field k j with Some (`String s) -> s | _ -> raise (Bad (Printf.sprintf "`%s` is not a string" k)) in
  let str_opt k j = match field k j with Some (`String s) -> Some s | None | Some `Null -> None | _ -> raise (Bad (k ^ " is not a string")) in
  let list k j = match field k j with Some (`List l) -> l | _ -> raise (Bad (Printf.sprintf "`%s` is not a list" k)) in
  let int k j = match field k j with Some (`Int n) -> n | _ -> raise (Bad (Printf.sprintf "`%s` is not an int" k)) in
  let bool k j = match field k j with Some (`Bool b) -> b | _ -> raise (Bad (Printf.sprintf "`%s` is not a bool" k)) in
  (* the top-level "dialect" decides (absent: Postgres) *)
  let doc () =
    let dialect = match str_opt "dialect" j with None | Some "pg" -> `Pg | Some "mssql" -> `Mssql | Some d -> raise (Bad ("dialect " ^ d)) in
    let mssql = dialect = `Mssql in
    let size j = if mssql then Some { precision = int "precision" j; scale = int "scale" j; maxlen = int "maxlen" j } else None in
    let param j = { pname = str "name" j; ptypname = str "typname" j; psize = size j } in
    let column j =
      { cname = str "name" j; ctypname = str "typname" j; notnull = bool "notnull" j; modifier = (if mssql then -1 else int "modifier" j);
        csize = size j }
    in
    let conflict = function
      | `String s -> { con_name = s; con_kind = None; con_columns = [] }
      | `Assoc _ as c ->
          {
            con_name = str "name" c;
            con_kind = str_opt "kind" c;
            con_columns =
              (match field "columns" c with
              | None | Some `Null -> []
              | Some _ -> List.map (function `String s -> s | _ -> raise (Bad "a conflict column is not a string")) (list "columns" c));
          }
      | _ -> raise (Bad "a conflict is neither a string nor an object")
    in
    let query j =
      let write, batch =
        match str "mode" j with
        | "read" -> (false, false)
        | "write" -> (true, false)
        | "batch" when mssql -> (true, true)
        | "read-batch" when mssql -> (false, true)  (* a read batch, read semantics *)
        | m -> raise (Bad ("mode " ^ m))
      in
      {
        dialect;
        file = str "file" j;
        name = str_opt "name" j;
        text = str "text" j;
        write;
        batch;
        target = str_opt "target" j;
        params = List.map param (list "params" j);
        columns = (match field "columns" j with None | Some `Null -> None | Some _ -> Some (List.map column (list "columns" j)));
        conflicts = List.map conflict (list "conflicts" j);
        join_nullable =
          (match field "outer_join_nullable" j with
          | None | Some `Null -> []
          | Some _ -> List.map (function `String s -> s | _ -> raise (Bad "an outer-join column is not a string")) (list "outer_join_nullable" j));
      }
    in
    { describe_at = str "describe_at" j; queries = List.map query (list "queries" j) }
  in
  try Ok (doc ()) with Bad m -> Error m

(* ---- names ---- *)

let is_alnum c = (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || (c >= '0' && c <= '9')
let is_upper c = c >= 'A' && c <= 'Z'
let is_lower_or_digit c = (c >= 'a' && c <= 'z') || (c >= '0' && c <= '9')

(* kebab: camelCase split with '-', lowercased, every other character '-', runs collapsed, no '-' at either end *)
let kebab s =
  let b = Buffer.create (String.length s + 4) in
  String.iteri
    (fun i c ->
      if is_alnum c then (
        if is_upper c && i > 0 && is_lower_or_digit s.[i - 1] then Buffer.add_char b '-';
        Buffer.add_char b (Char.lowercase_ascii c))
      else Buffer.add_char b '-')
    s;
  let parts = List.filter (( <> ) "") (String.split_on_char '-' (Buffer.contents b)) in
  String.concat "-" parts

let name_of_file path =
  let p = if Filename.check_suffix path ".sql" then Filename.chop_suffix path ".sql" else path in
  kebab p

(* [file] relative to [root] when it lies under it *)
let rec strip_dot s = if String.starts_with ~prefix:"./" s then strip_dot (String.sub s 2 (String.length s - 2)) else s

let relative ~root file =
  let file = strip_dot file in
  match Option.map strip_dot root with
  | None | Some ("" | ".") -> file
  | Some r ->
      let r = if String.ends_with ~suffix:"/" r then r else r ^ "/" in
      if String.starts_with ~prefix:r file then String.sub file (String.length r) (String.length file - String.length r) else file

(* blog-posts -> BlogPosts; a leading digit gets N (Mlname.file_module's rule) *)
let module_of_name k =
  let m = String.concat "" (List.map String.capitalize_ascii (String.split_on_char '-' k)) in
  if m <> "" && m.[0] >= '0' && m.[0] <= '9' then "N" ^ m else m

let file_base_of_name k = String.uncapitalize_ascii (module_of_name k)

(* a field's nl name from a column or placeholder name (createdAt -> created-at, session.role ->
   session-role, accountid? -> accountid) *)
let field_name s =
  let k = kebab s in
  if k = "" then "column" else if k.[0] >= '0' && k.[0] <= '9' then "c-" ^ k else k

(* a constructor's nl name from a constraint name (orders_invoice_key -> Orders-invoice-key) *)
let ctor_name s = String.capitalize_ascii (field_name s)

(* ---- the type map ---- *)

type decode = Leaf of string | Hook of string

type leaf = { nl : string; ml : string; enc : string; dec : decode }

let plain nl f = { nl; ml = nl; enc = "Nl_rt.Sql.of_" ^ f; dec = Leaf ("Nl_rt.Sql.to_" ^ f ^ "_opt") }
let hooked nl prefix = { nl; ml = "int"; enc = prefix ^ "_to_sql"; dec = Hook (prefix ^ "_of_sql") }
let text = plain "string" "string"

let numeric_scale modifier = (modifier - 4) land 0xffff

let leaf_of ~typname ~modifier : (leaf * [ `Naive_timestamp | `Numeric_scale ] option, [ `Unsupported ]) result =
  match typname with
  | "int2" | "int4" | "int8" -> Ok (plain "int" "int", None)
  | "bool" -> Ok (plain "bool" "bool", None)
  | "text" | "varchar" | "bpchar" | "name" | "uuid" | "citext" | "json" | "jsonb" | "bytea" -> Ok (text, None)
  | "float4" | "float8" -> Ok (plain "float" "float", None)
  | "numeric" -> (
      match numeric_scale modifier with
      | 2 -> Ok (hooked "Decimal.cents" "Nl_rt.Decimal.cents", None)
      | 4 -> Ok (hooked "Decimal.bp" "Nl_rt.Decimal.bp", None)
      | 6 -> Ok (hooked "Decimal.micros" "Nl_rt.Decimal.micros", None)
      | _ -> Ok (text, Some `Numeric_scale))
  | "timestamptz" -> Ok (hooked "Instant.t" "Nl_rt.Time.instant", None)
  | "timestamp" -> Ok (text, Some `Naive_timestamp)
  | "date" -> Ok (hooked "Date.t" "Nl_rt.Time.date", None)
  | _ -> Error `Unsupported

let nl_type_of ~typname ~modifier ~notnull =
  Result.map (fun (l, w) -> ((if notnull then l.nl else "(option " ^ l.nl ^ ")"), w)) (leaf_of ~typname ~modifier)

(* ---- the MSSQL type map ---- *)

type warning = [ `Naive_timestamp | `Numeric_scale | `Money | `Bp_range ]

(* the nl leaf of a server type, its warning, or no nl type *)
let mssql_leaf_of ~typname ~(size : size) : (leaf * warning option, [ `Unsupported ]) result =
  match typname with
  | "bit" -> Ok (plain "bool" "bool", None)
  | "tinyint" | "smallint" | "int" | "bigint" -> Ok (plain "int" "int", None)
  | "varchar" | "nvarchar" | "char" | "nchar" | "uniqueidentifier" | "time" -> Ok (text, None)
  | "decimal" | "numeric" -> (
      match size.scale with
      | 2 -> Ok (hooked "Decimal.cents" "Nl_rt.Decimal.cents", None)
      | 4 -> Ok (hooked "Decimal.bp" "Nl_rt.Decimal.bp", Some `Bp_range)
      | 6 -> Ok (hooked "Decimal.micros" "Nl_rt.Decimal.micros", None)
      | _ -> Ok (text, Some `Numeric_scale))
  | "money" | "smallmoney" -> Ok (text, Some `Money)
  | "float" | "real" -> Ok (plain "float" "float", None)
  | "date" -> Ok (hooked "Date.t" "Nl_rt.Time.date", None)
  | "datetimeoffset" -> Ok (hooked "Instant.t" "Nl_rt.Time.instant", None)
  | "datetime2" | "datetime" | "smalldatetime" -> Ok (text, Some `Naive_timestamp)
  | _ -> Error `Unsupported

(* a parameter's declared type as it is sent (the server's own, not the nl leaf's), as the OCaml
   [Nl_rt.Sql.sqltype] expression of the generated ptypes list; None: no parameter type (time, xml, ...) *)
let mssql_sqltype ~typname ~(size : size) : string option =
  let len = if size.maxlen < 0 then "None" else Printf.sprintf "(Some %d)" size.maxlen in
  let t s = Some ("Nl_rt.Sql." ^ s) in
  match typname with
  | "bit" -> t "Bit"
  | "tinyint" -> t "Int Nl_rt.Sql.I1"
  | "smallint" -> t "Int Nl_rt.Sql.I2"
  | "int" -> t "Int Nl_rt.Sql.I4"
  | "bigint" -> t "Int Nl_rt.Sql.I8"
  | "decimal" | "numeric" -> t (Printf.sprintf "Decimal (%d, %d)" size.precision size.scale)
  | "money" -> t "Decimal (19, 4)"
  | "smallmoney" -> t "Decimal (10, 4)"
  | "float" -> t "Float Nl_rt.Sql.F8"
  | "real" -> t "Float Nl_rt.Sql.F4"
  | "nvarchar" | "nchar" -> t ("Nvarchar " ^ len)
  | "varchar" | "char" -> t ("Varchar " ^ len)
  | "uniqueidentifier" -> t "Guid"
  | "date" -> t "Date"
  | "datetime2" -> t (Printf.sprintf "Datetime2 %d" size.scale)
  | "datetime" -> t "Datetime2 3"
  | "smalldatetime" -> t "Datetime2 0"
  | "datetimeoffset" -> t (Printf.sprintf "Datetimeoffset %d" size.scale)
  | "varbinary" | "binary" -> t ("Varbinary " ^ len)
  | _ -> None

let mssql_type_of ~typname ~size ~notnull =
  Result.map (fun (l, w) -> ((if notnull then l.nl else "(option " ^ l.nl ^ ")"), w)) (mssql_leaf_of ~typname ~size)

(* a system_type_name (nvarchar(50), decimal(19,4), datetime2(7), varbinary(max), int) as its base
   name and sizes: one argument is the scale of a time type and the length of any other (max: -1); decimal and
   numeric take precision and scale; absent, a time type's scale is 7 and a decimal is (18,0) *)
let system_type name =
  let name = String.lowercase_ascii (String.trim name) in
  let base, args =
    match String.index_opt name '(' with
    | None -> (name, [])
    | Some i ->
        let inner = String.sub name (i + 1) (String.length name - i - 1) in
        let inner = match String.index_opt inner ')' with Some j -> String.sub inner 0 j | None -> inner in
        (String.trim (String.sub name 0 i), List.map String.trim (String.split_on_char ',' inner))
  in
  let n s = if s = "max" then -1 else Option.value (int_of_string_opt s) ~default:0 in
  let timed = List.mem base [ "datetime2"; "datetimeoffset"; "time" ] in
  let size =
    match args with
    | [ p; s ] -> { precision = n p; scale = n s; maxlen = 0 }
    | [ a ] when timed -> { precision = 0; scale = n a; maxlen = 0 }
    | [ a ] when base = "decimal" || base = "numeric" -> { precision = n a; scale = 0; maxlen = 0 }
    | [ a ] -> { precision = 0; scale = 0; maxlen = n a }
    | _ when timed -> { precision = 0; scale = 7; maxlen = 0 }
    | _ when base = "decimal" || base = "numeric" -> { precision = 18; scale = 0; maxlen = 0 }
    | _ -> { precision = 0; scale = 0; maxlen = 0 }
  in
  (base, size)

(* [Sql_text.tsql_tokens] with each word as written (that lexer lowercases them; a case-sensitive
   database needs the target's own spelling for object_id). The same branches as that lexer, the one change marked. *)
let tsql_spelled_tokens s =
  let open Sql_text in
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
          (* the one change: the word as written *)
          let w = Stdlib.String.sub s i (j - i) in
          if Stdlib.String.lowercase_ascii w = "go" && line_alone i j then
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

(* the DML targets of a T-SQL text (insert [top (n) [percent]] [into] T, update [top (n)] T,
   delete [top (n)] [from] T, merge [top (n)] [into] T, at paren depth 0), in order, without repeats, spelled as
   written: the tables whose unique constraints and indexes are its conflicts. An alias as the target (update a
   set .. from t a) is not resolved. *)
let tsql_targets text =
  let open Sql_text in
  let lc = String.lowercase_ascii in
  let not_name = [ "set"; "top"; "from"; "into"; "when"; "output"; "where"; "values"; "default"; "using"; "with" ] in
  let rec name acc = function
    | Tword w :: rest when acc <> [] || not (List.mem (lc w) not_name || List.mem (lc w) tsql_heads) -> dotted (w :: acc) rest
    | Tname n :: rest -> dotted (n :: acc) rest
    | _ -> None
  and dotted acc = function Top "." :: rest -> name acc rest | _ -> Some (String.concat "." (List.rev acc)) in
  (* top (expr) [percent]: the parenthesised expression is skipped whole *)
  let rec close d = function
    | [] -> []
    | Top "(" :: rest -> close (d + 1) rest
    | Top ")" :: rest -> if d = 1 then rest else close (d - 1) rest
    | _ :: rest -> close d rest
  in
  let skip_top = function
    | Tword w :: (Top "(" :: _ as r) when lc w = "top" -> (
        match close 0 r with Tword p :: rest when lc p = "percent" -> rest | rest -> rest)
    | r -> r
  in
  let rec go d acc = function
    | [] -> List.rev acc
    | Top "(" :: rest -> go (d + 1) acc rest
    | Top ")" :: rest -> go (d - 1) acc rest
    | Tword k :: rest when d = 0 && List.mem (lc k) [ "insert"; "update"; "delete"; "merge" ] -> (
        let after =
          match (lc k, skip_top rest) with
          | ("insert" | "merge"), Tword w :: r when lc w = "into" -> r
          | "delete", Tword w :: r when lc w = "from" -> r
          | _, r -> r
        in
        match name [] after with Some t when not (List.mem t acc) -> go d (t :: acc) rest | _ -> go d acc rest)
    | _ :: rest -> go d acc rest
  in
  go 0 [] (tsql_spelled_tokens text)

(* ---- diagnostics ---- *)

let clip = Derive_util.clip
let diag ~file code msg = Diag.make ~code ~span:{ Loc.dummy with file } ~path:[] msg

(* ---- one module ---- *)

(* [stype]: an MSSQL parameter's declared type, the OCaml Nl_rt.Sql.sqltype of the ptypes list.
   [note]: why the field is not named like its wire name (a parameter beside a column of its name took -in;
   a [true]/[false] took -in or -col); such a field carries its (key ..) *)
type field = { fname : string; wire : string; typname : string; leaf : leaf; null : bool; note : string option; stype : string option }

let ml_field f = Mlname.value f.fname
let ml_type f = if f.null then f.leaf.ml ^ " option" else f.leaf.ml
let nl_type f = if f.null then "(option " ^ f.leaf.nl ^ ")" else f.leaf.nl

type shape = {
  q : query;
  kname : string;  (* kebab name: diagnostics and the clash check *)
  pfields : field list;
  rfields : field list option;
  ctors : (string * string) list option;  (* (constraint, nl constructor) of a write with a target *)
}

(* one OCaml comment line above the .ml's conflict type naming each entry's kind and columns, when any
   has a kind (the .nli carries none); a bare-name entry prints as its name alone; clipped as the other
   generated notes *)
let conflicts_note (q : query) =
  if not (List.exists (fun c -> c.con_kind <> None) q.conflicts) then None
  else
    let one c =
      match (c.con_kind, c.con_columns) with
      | None, _ -> c.con_name
      | Some k, [] -> Printf.sprintf "%s (%s)" c.con_name k
      | Some k, cols -> Printf.sprintf "%s (%s: %s)" c.con_name k (String.concat ", " cols)
    in
    Some (clip 160 ("conflicts: " ^ String.concat ", " (List.map one q.conflicts)))

let ml_comment_safe s =
  let s = String.map (function '\n' | '\r' -> ' ' | '"' -> '\'' | ch -> ch) s in
  Str.global_replace (Str.regexp_string "*)") "* )" (Str.global_replace (Str.regexp_string "(*") "( *" s)

let ml_comment n = "(* " ^ ml_comment_safe n ^ " *)"

let header_comment ~source ~stamp = Printf.sprintf "generated by nl sql-gen from %s (describe_at %s); regenerate, do not edit" source stamp

let record_nli name fs =
  let item f = if f.note <> None then Printf.sprintf "(%s : %s (key %S))" f.fname (nl_type f) f.wire else Printf.sprintf "(%s : %s)" f.fname (nl_type f) in
  Printf.sprintf "(type %s (record %s))" name (String.concat " " (List.map item fs))

let rename_notes s =
  List.filter_map
    (fun f -> f.note)
    (Option.value s.rfields ~default:[] @ s.pfields)

(* the .nli carries no header and no notes; (key "…") carries each rename and the
   conflict variant the constraints. The .ml keeps its OCaml comments. *)
let nli_text s =
  let kind =
    match (s.q.write, s.ctors) with
    | false, _ -> "Sql.read"
    | true, Some _ -> "(Sql.write conflict)"
    | true, None -> "(Sql.write Sql.any-conflict)"
  in
  let lines =
    (if s.pfields = [] then [] else [ record_nli "params" s.pfields ])
    @ (match s.rfields with Some fs -> [ record_nli "row" fs ] | None -> [])
    @ (match s.ctors with Some cs -> [ Printf.sprintf "(type conflict (| %s))" (String.concat " " (List.map snd cs)) ] | None -> [])
    @ [ Printf.sprintf "(val query : (%s %s %s %s)%s)"
          (* an MSSQL query is an Mssql.query *)
          (match s.q.dialect with `Pg -> "Sql.query" | `Mssql -> "Mssql.query")
          (if s.pfields = [] then "unit" else "params")
          (if s.rfields = None then "unit" else "row") kind
          (* a bare DML write is (countable), so lint/sql-blind-write sees its [exec]; the
             T-SQL twin under MSSQL (a batch never is) *)
          (let counted = match s.q.dialect with `Pg -> Sql_text.counted | `Mssql -> fun t -> (not s.q.batch) && Sql_text.tsql_counted t in
           if s.q.write && s.rfields = None && counted s.q.text then " (countable)" else "") ]
  in
  String.concat "\n" lines ^ "\n"

let ocaml_string s =
  let contains sub =
    let n = String.length sub in
    let rec go i = i + n <= String.length s && (String.sub s i n = sub || go (i + 1)) in
    go 0
  in
  let rec free id = if contains ("|" ^ id ^ "}") then free (id ^ "x") else id in
  let id = free "sql" in
  Printf.sprintf "{%s|%s|%s}" id s id

let record_ml name fs =
  Printf.sprintf "type %s = { %s }" name (String.concat "; " (List.map (fun f -> Printf.sprintf "%s : %s" (ml_field f) (ml_type f)) fs))

let enc f =
  let x = "p." ^ ml_field f in
  if f.null then Printf.sprintf "Nl_rt.Sql.of_option %s %s" f.leaf.enc x else Printf.sprintf "%s %s" f.leaf.enc x

let dec_fn f = match f.leaf.dec with Leaf g -> "(leaf " ^ g ^ ")" | Hook g -> "(hook " ^ g ^ ")"

let ml_text ~source ~stamp s =
  let b = Buffer.create 1024 in
  let line l = Buffer.add_string b l; Buffer.add_char b '\n' in
  line (ml_comment (header_comment ~source ~stamp));
  List.iter (fun n -> line (ml_comment n)) (rename_notes s);
  if s.pfields <> [] then (line ""; line (record_ml "params" s.pfields));
  Option.iter (fun fs -> line ""; line (record_ml "row" fs)) s.rfields;
  Option.iter
    (fun cs ->
      line "";
      Option.iter (fun n -> line (ml_comment n)) (conflicts_note s.q);
      line ("type conflict = " ^ String.concat " | " (List.map (fun (_, c) -> Mlname.ctor c) cs)))
    s.ctors;
  if s.pfields <> [] then (
    line "";
    line "let params_to_sql (p : params) : (string * Nl_rt.Sql.value) list =";
    line ("  [ " ^ String.concat ";\n    " (List.map (fun f -> Printf.sprintf "(%S, %s)" f.wire (enc f)) s.pfields) ^ " ]"));
  Option.iter
    (fun fs ->
      let any p = List.exists p fs in
      line "";
      line "let row_of_sql (sql_row : Nl_rt.Sql.row) : (row, Nl_rt.Sql.decode_error) result =";
      line "  let ( let* ) = Result.bind in";
      if any (fun f -> not f.null) then
        line
          "  let req k dec r = match Nl_rt.Sql.column_opt r k with None -> Error (Nl_rt.Sql.Missing_column k) | Some v -> if Nl_rt.Sql.is_null v then Error (Nl_rt.Sql.Null_column k) else dec k v in";
      if any (fun f -> f.null) then
        line
          "  let opt k dec r = match Nl_rt.Sql.column_opt r k with None -> Error (Nl_rt.Sql.Missing_column k) | Some v -> if Nl_rt.Sql.is_null v then Ok None else Result.map Option.some (dec k v) in";
      if any (fun f -> match f.leaf.dec with Leaf _ -> true | Hook _ -> false) then
        line
          "  let leaf f k v = match f v with Some x -> Ok x | None -> Error (Nl_rt.Sql.Bad_column (k, Option.value (Nl_rt.Sql.to_string_opt v) ~default:\"\")) in";
      if any (fun f -> match f.leaf.dec with Hook _ -> true | Leaf _ -> false) then
        line "  let hook f k v = match f v with Ok x -> Ok x | Error s -> Error (Nl_rt.Sql.Bad_column (k, s)) in";
      List.iteri
        (fun i f -> line (Printf.sprintf "  let* c%d = %s %S %s sql_row in" (i + 1) (if f.null then "opt" else "req") f.wire (dec_fn f)))
        fs;
      line
        (Printf.sprintf "  Ok ({ %s } : row)" (String.concat "; " (List.mapi (fun i f -> Printf.sprintf "%s = c%d" (ml_field f) (i + 1)) fs))))
    s.rfields;
  Option.iter
    (fun cs ->
      line "";
      line "let conflict_of_sql = function";
      List.iter (fun (k, c) -> line (Printf.sprintf "  | %S -> Some %s" k (Mlname.ctor c))) cs;
      line "  | _ -> None")
    s.ctors;
  (* the declared parameter types, by placeholder name, in the described order *)
  if s.q.dialect = `Mssql && s.pfields <> [] then (
    line "";
    line "let ptypes : (string * Nl_rt.Sql.sqltype) list =";
    line
      ("  [ "
      ^ String.concat ";\n    " (List.map (fun f -> Printf.sprintf "(%S, %s)" f.wire (Option.value f.stype ~default:"Nl_rt.Sql.Unsupported \"?\"")) s.pfields)
      ^ " ]"));
  line "";
  let params = if s.pfields = [] then "Nl_rt.Sql.no_params" else "params_to_sql" in
  let rows = if s.rfields = None then "Nl_rt.Sql.no_rows" else "row_of_sql" in
  let conflicts = if s.ctors = None then "Nl_rt.Sql.any_conflict_of_sql" else "conflict_of_sql" in
  let ptypes = if s.pfields = [] then "[]" else "ptypes" in
  (match (s.q.dialect, s.q.write, s.q.batch) with
  | `Pg, false, _ -> line (Printf.sprintf "let query = Nl_rt.Sql.read_query %s %s %s" (ocaml_string s.q.text) params rows)
  | `Pg, true, _ -> line (Printf.sprintf "let query = Nl_rt.Sql.write_query %s %s %s %s" (ocaml_string s.q.text) params rows conflicts)
  | `Mssql, false, true -> line (Printf.sprintf "let query = Nl_rt.Sql.mssql_read_batch_query %s %s %s %s" (ocaml_string s.q.text) params ptypes rows)
  | `Mssql, false, _ -> line (Printf.sprintf "let query = Nl_rt.Sql.mssql_read_query %s %s %s %s" (ocaml_string s.q.text) params ptypes rows)
  | `Mssql, true, b ->
      line
        (Printf.sprintf "let query = Nl_rt.Sql.mssql_%s_query %s %s %s %s %s" (if b then "batch" else "write") (ocaml_string s.q.text) params ptypes
           rows conflicts));
  Buffer.contents b

(* ---- shaping a query: the type map, warnings, unsupported types ---- *)

let warn_of ~file ~what ~name ~typname ~modifier ~size (w : warning option) =
  match (w, size) with
  | None, _ -> []
  | Some `Naive_timestamp, Some _ ->
      (* datetime2/datetime/smalldatetime are wall-clock readings, as Postgres timestamp *)
      [ diag ~file "sql/naive-timestamp"
          (Printf.sprintf "%s `%s` is %s (no time zone): typed string; use datetimeoffset or cast in SQL" what (clip 40 name) typname) ]
  | Some `Naive_timestamp, None ->
      [ diag ~file "sql/naive-timestamp"
          (Printf.sprintf "%s `%s` is timestamp (no time zone): typed string; use timestamptz or cast in SQL" what (clip 40 name)) ]
  | Some `Numeric_scale, Some s ->
      [ diag ~file "sql/numeric-scale"
          (Printf.sprintf "%s `%s` is %s(%d,%d): typed string; use decimal(…,2), (…,4) or (…,6) or cast in SQL" what (clip 40 name) typname
             s.precision s.scale) ]
  | Some `Numeric_scale, None when what = "parameter" ->
      (* a parameter has no scale of its own; the server rounds the text on assignment *)
      [ diag ~file "sql/numeric-scale"
          (Printf.sprintf "parameter `%s` is numeric: typed string, and the server rounds to the column's scale silently; cast it in SQL (::numeric(p,2))"
             (clip 40 name)) ]
  | Some `Numeric_scale, None ->
      [ diag ~file "sql/numeric-scale"
          (Printf.sprintf "%s `%s` is %s with %s: typed string; use numeric(…,2), (…,4) or (…,6) or cast in SQL" what
             (clip 40 name) typname
             (if modifier < 4 then "no declared scale" else Printf.sprintf "scale %d" (numeric_scale modifier))) ]
  | Some `Bp_range, _ ->
      (* scale 4 is Decimal.bp, whose range is ±100.0000; the ticks alternative is named *)
      [ diag ~file "sql/numeric-scale"
          (Printf.sprintf "%s `%s` is %s(%d,4): Decimal.bp, ±100.0000 (beyond: a decode error); for amounts use Decimal.ticks or cast" what
             (clip 40 name) typname (match size with Some s -> s.precision | None -> 0)) ]
  | Some `Money, _ ->
      (* money has no nl leaf of its own *)
      [ diag ~file "sql/money-column"
          (Printf.sprintf "%s `%s` is %s: typed string; cast to decimal(19,2) for `Decimal.cents`" what (clip 40 name) typname) ]

(* sql/float-column: a money column in a float; the advice names the fixed type, which SQL Server
   calls decimal *)
let float_warn ~file ~what ~mssql f =
  if f.leaf.nl = "float" && Lint.money_name_matches (Mlname.value f.fname) then
    [ diag ~file "sql/float-column"
        (Printf.sprintf "%s `%s` is %s: money in a float; use %s(…,2) or cast in SQL" what (clip 40 f.wire) f.typname
           (if mssql then "decimal" else "numeric")) ]
  else []

(* the fields of one query side, or the unsupported-type errors; [size] is Some under MSSQL, whose parameters also
   need a declared type *)
let fields ~file ~what items =
  List.fold_left
    (fun (ok, ws, errs) (name, typname, modifier, size, null) ->
      let looked =
        match size with
        | None -> (leaf_of ~typname ~modifier :> (leaf * warning option, [ `Unsupported | `No_param_type ]) result)
        | Some size -> (
            match mssql_leaf_of ~typname ~size with
            | Ok _ when what = "parameter" && mssql_sqltype ~typname ~size = None -> Error `No_param_type
            | r -> (r :> (leaf * warning option, [ `Unsupported | `No_param_type ]) result))
      in
      match looked with
      | Error `No_param_type ->
          (* the type has a column leaf; only the parameter direction is missing *)
          let e =
            diag ~file "sql/unsupported-type"
              (Printf.sprintf "parameter `%s` of %s has type %s, which nl cannot send as a parameter: cast it in SQL; query left out"
                 (clip 24 name) (clip 32 file) (clip 16 typname))
          in
          (ok, ws, errs @ [ e ])
      | Error `Unsupported ->
          let e =
            diag ~file "sql/unsupported-type"
              (Printf.sprintf "%s `%s` of %s has type %s, which has no nl type: cast it in SQL; query left out" what (clip 24 name)
                 (clip 32 file) (clip 16 typname))
          in
          (ok, ws, errs @ [ e ])
      | Ok (leaf, w) ->
          let stype = Option.bind size (fun size -> mssql_sqltype ~typname ~size) in
          let f = { fname = field_name name; wire = name; typname; leaf; null; note = None; stype } in
          (ok @ [ f ], ws @ warn_of ~file ~what ~name ~typname ~modifier ~size w @ float_warn ~file ~what ~mssql:(size <> None) f, errs))
    ([], [], []) items

(* ---- outer joins ---- *)

(* The statement's own tokens: those at paren depth 0, with each depth-0 parenthesis kept and its contents dropped
   (a subquery, a CTE body, a function's arguments) *)
let top_tokens text =
  let rec go d acc = function
    | [] -> List.rev acc
    | Sql_text.Op "(" :: r -> go (d + 1) (if d = 0 then Sql_text.Op "(" :: acc else acc) r
    | Sql_text.Op ")" :: r -> go (d - 1) (if d = 1 then Sql_text.Op ")" :: acc else acc) r
    | t :: r -> go d (if d = 0 then t :: acc else acc) r
  in
  go 0 [] (Sql_text.tokens text)

let outer_join_nullable text cols =
  let open Sql_text in
  let ts = top_tokens text in
  let rec kind k = function
    | [] -> k
    | Word ("right" | "full") :: (Word "outer" :: Word "join" :: _ | Word "join" :: _) -> `Any
    | Word "left" :: (Word "outer" :: Word "join" :: rest | Word "join" :: rest) -> kind `Left rest
    | _ :: rest -> kind k rest
  in
  (* a relation named after from / join: unquoted, its last dotted segment; a subquery, a function, a quoted or
     lateral one cannot be told *)
  let rec rel = function
    | Word "only" :: rest -> rel rest
    | Word "lateral" :: _ -> None
    | Word _ :: Op "." :: (Word _ :: _ as rest) -> rel rest
    | Word _ :: Op "(" :: _ -> None
    | Word a :: _ -> Some a
    | _ -> None
  in
  let rec first = function [] -> None | Word "from" :: rest -> rel rest | _ :: rest -> first rest in
  let rec joined acc = function [] -> acc | Word "join" :: rest -> joined (rel rest :: acc) rest | _ :: rest -> joined acc rest in
  let nn = List.map (fun (_, _, n) -> n) cols in
  match kind `None ts with
  | `None -> (nn, [])
  | k ->
      let keep =
        match (k, first ts) with
        | `Left, Some f when not (List.mem (Some f) (joined [] ts)) -> Some f
        | _ -> None
      in
      let nn' = List.map (fun (_, r, n) -> n && keep <> None && r = keep) cols in
      (nn', List.concat (List.map2 (fun (c, _, n) n' -> if n && not n' then [ c ] else []) cols nn'))

let outer_join_warning ~file names =
  let shown = String.concat ", " (List.map (fun n -> "`" ^ clip 24 n ^ "`") names) in
  diag ~file "sql/outer-join-nullability"
    (let one = List.length names = 1 in
     Printf.sprintf "%s %s typed option: an outer join can null %s; coalesce in SQL to keep a plain type" (clip 80 shown)
       (if one then "is" else "are") (if one then "it" else "them"))

(* the describe document's mode and parameter names, recomputed from the text with the lexer the
   compiler uses; a document that disagrees (hand-edited, stale) is refused for that query *)
let neither_msg = "neither a read nor a write statement: a read is select/values/table/show/explain or a with ending in one"

(* an MSSQL text's kind; DDL and the refused features are no query *)
let tsql_neither_msg = "DDL, #temp, GO, set nocount, set implicit_transactions and transaction control are no query (sql/unsupported-feature)"

let consistent q =
  let file = q.file in
  let mode, names =
    match q.dialect with
    | `Pg -> ((match Sql_text.statement q.text with `Read -> Some (false, false) | `Write _ -> Some (true, false) | `Other -> None), snd (Sql_text.rewrite q.text))
    | `Mssql ->
        ( (match Sql_text.tsql_kind q.text with `Read -> Some (false, false) | `Write -> Some (true, false) | `Batch -> Some (if q.batch && Sql_text.tsql_read_batch ~many:false q.text = None then (q.write, true) else (true, true)) | `Ddl | `Refused _ -> None),
          snd (Sql_text.tsql_rewrite q.text) )
  in
  let names = List.sort_uniq compare names in
  let given = List.sort_uniq compare (List.map (fun p -> p.pname) q.params) in
  let says (w, b) = if b && not w then "read-batch" else if b then "batch" else if w then "write" else "read" in
  match mode with
  | None when q.dialect = `Mssql -> [ diag ~file "sql/describe-failed" (Printf.sprintf "%s: %s" (clip 40 file) tsql_neither_msg) ]
  | None -> [ diag ~file "sql/describe-failed" (Printf.sprintf "%s: %s" (clip 40 file) neither_msg) ]
  | Some k when q.dialect = `Mssql && k <> (q.write, q.batch) ->
      [ diag ~file "sql/describe-failed"
          (Printf.sprintf "%s: the document says %s but the text is a %s; describe it again" (clip 60 file) (says (q.write, q.batch)) (says k)) ]
  | Some (w, _) when w <> q.write ->
      [ diag ~file "sql/describe-failed"
          (Printf.sprintf "%s: the document says %s but the text is a %s; describe it again" (clip 60 file) (if q.write then "write" else "read")
             (if w then "write" else "read")) ]
  | Some _ when names <> given || List.length q.params <> List.length names ->
      [ diag ~file "sql/describe-failed"
          (Printf.sprintf "%s: the document's params are not the text's placeholders; describe it again" (clip 80 file)) ]
  | Some _ -> []

let shape ~root q =
  let file = q.file in
  let kname = match q.name with Some n -> kebab n | None -> name_of_file (relative ~root file) in
  let pf, pw, pe = fields ~file ~what:"parameter" (List.map (fun p -> (p.pname, p.ptypname, -1, p.psize, false)) q.params) in
  let cols = match q.columns with Some (_ :: _ as cs) -> Some cs | _ -> None in
  let rf, rw, re =
    match cols with
    | None -> (None, [], [])
    | Some cs ->
        let f, w, e = fields ~file ~what:"column" (List.map (fun c -> (c.cname, c.ctypname, c.modifier, c.csize, not c.notnull)) cs) in
        (Some f, w, e)
  in
  let ctors =
    match (q.write, q.target, q.conflicts) with
    | true, Some _, (_ :: _ as cs) -> Some (List.map (fun c -> (c.con_name, ctor_name c.con_name)) cs)
    | _ -> None
  in
  (* [true] and [false] are nl keywords, so a field of that name would not parse in the .nli *)
  let keyword suffix what f =
    if List.mem f.fname [ "true"; "false" ] then
      { f with fname = f.fname ^ suffix; note = Some (Printf.sprintf "%s `%s` is field `%s%s`: `%s` is an nl keyword" what (clip 40 f.wire) f.fname suffix f.fname) }
    else f
  in
  let rf = Option.map (List.map (keyword "-col" "column")) rf and pf = List.map (keyword "-in" "param") pf in
  let taken = List.map (fun f -> Mlname.value f.fname) (Option.value rf ~default:[]) in
  let pf =
    List.map
      (fun f ->
        if List.mem (Mlname.value f.fname) taken then
          { f with fname = f.fname ^ "-in"; note = Some (Printf.sprintf "param `%s` is field `%s-in`: the row has a column `%s`" f.wire f.fname f.wire) }
        else f)
      pf
  in
  match consistent q @ pe @ re with
  | [] ->
      let jw = if q.join_nullable = [] then [] else [ outer_join_warning ~file q.join_nullable ] in
      (* lint/sql-status-write's rule over the described text *)
      let sw =
        match if q.write && not q.batch then Sql_lint_text.status_write q.dialect q.text else None with
        | Some col -> [ diag ~file "sql/status-write" (Sql_lint_text.status_write_message col) ]
        | None -> []
      in
      Ok ({ q; kname; pfields = pf; rfields = rf; ctors }, pw @ rw @ jw @ sw)
  | es -> Error es

(* ---- clashes ---- *)

let dups key l =
  let rec go seen = function
    | [] -> []
    | x :: t -> if List.mem (key x) seen then x :: go seen t else go (key x :: seen) t
  in
  go [] l

let builtin_ctors = [ "Some"; "None"; "Ok"; "Error"; "True"; "False" ]

let clashes shapes =
  (* keyed on the lowercased file base, so names that differ only in case (hutTags, huttags)
     clash too: on a case-insensitive file system one would overwrite the other *)
  let key s = String.lowercase_ascii (file_base_of_name s.kname) in
  let modules =
    List.map
      (fun s ->
        let first = List.find (fun t -> key t = key s) shapes in
        let m = module_of_name first.kname in
        diag ~file:s.q.file "sql/name-clash"
          (Printf.sprintf "%s and %s both name the module `%s` (case aside): rename one file" (clip 36 first.q.file) (clip 36 s.q.file) (clip 24 m)))
      (dups key shapes)
  in
  let ocaml =
    List.filter_map
      (fun s ->
        let m = module_of_name s.kname in
        if List.mem m Mlname.emitted_modules || m = "" then
          Some (diag ~file:s.q.file "sql/name-clash" (Printf.sprintf "module `%s` would hide the OCaml module of that name: rename %s" (clip 24 m) (clip 48 s.q.file)))
        else None)
      shapes
  in
  let inner s =
    let fs = s.pfields @ Option.value s.rfields ~default:[] in
    let fields =
      List.map
        (fun f ->
          diag ~file:s.q.file "sql/name-clash"
            (Printf.sprintf "two fields of `%s` are named `%s` (a module's field names are unique): alias a column in SQL" (clip 30 s.kname)
               (clip 30 f.fname)))
        (dups (fun f -> Mlname.value f.fname) fs)
    in
    let cs = Option.value s.ctors ~default:[] in
    let ctors =
      List.map
        (fun (k, c) ->
          diag ~file:s.q.file "sql/name-clash"
            (Printf.sprintf "constraint `%s` of `%s` maps to constructor `%s`, which is taken: rename the constraint" (clip 40 k)
               (clip 30 s.kname) (clip 30 c)))
        (dups (fun (_, c) -> Mlname.ctor c) cs @ List.filter (fun (_, c) -> List.mem (Mlname.ctor c) builtin_ctors) cs)
    in
    fields @ ctors
  in
  modules @ ocaml @ List.concat_map inner shapes

(* ---- --authed ---- *)

(* [rel] (a --root-relative path) lies under the --authed directory [dir] *)
let under dir rel =
  let dir = strip_dot dir in
  let dir = if String.ends_with ~suffix:"/" dir then dir else dir ^ "/" in
  String.starts_with ~prefix:dir rel

let unauthed ~root ~authed (q : query) =
  let rel = relative ~root q.file in
  List.filter_map
    (fun (dir, name) ->
      if under dir rel && not (List.exists (fun (p, _, _) -> p = name) (Sql_text.placeholders q.text)) then
        Some
          (diag ~file:q.file "sql/unauthed-query"
             (Printf.sprintf "%s is under %s but its text has no @%s: every query there must filter by it" (clip 36 q.file)
                (clip 24 dir) (clip 24 name)))
      else None)
    authed

(* an --authed directory no query lies under: a misspelt or stale directory guards nothing *)
let authed_unmatched ~root ~authed (qs : query list) =
  List.filter_map
    (fun (dir, name) ->
      if List.exists (fun (q : query) -> under dir (relative ~root q.file)) qs then None
      else
        Some
          (diag ~file:dir "sql/authed-unmatched"
             (Printf.sprintf "--authed %s=@%s matches no query of the describe document: check the directory and --root" (clip 40 dir)
                (clip 40 name))))
    authed

(* ---- run ---- *)

let module_pair ~source ~stamp s = (nli_text s, ml_text ~source ~stamp s)

let rec mkdir_p d =
  if not (Sys.file_exists d) then (
    mkdir_p (Filename.dirname d);
    Sys.mkdir d 0o755)

let write_file path s = Out_channel.with_open_bin path (fun oc -> Out_channel.output_string oc s)

let run ~source ~describe ~out ~authed ~root =
  match parse describe with
  | Error m -> Error [ diag ~file:source "sql/describe-failed" (Printf.sprintf "%s is not a describe document: %s" (clip 60 source) (clip 80 m)) ]
  | Ok d -> (
      (* an unmatched --authed directory fails closed, like an unauthed query: nothing is written *)
      let auth = authed_unmatched ~root ~authed d.queries @ List.concat_map (unauthed ~root ~authed) d.queries in
      let results = List.map (shape ~root) d.queries in
      let shapes = List.filter_map (function Ok (s, _) -> Some s | Error _ -> None) results in
      let warnings = List.concat_map (function Ok (_, w) -> w | Error _ -> []) results in
      let unsupported = List.concat_map (function Error e -> e | Ok _ -> []) results in
      match auth @ clashes shapes with
      | _ :: _ as es -> Error (es @ unsupported @ warnings)
      | [] ->
          mkdir_p out;
          List.iter
            (fun s ->
              let nli, ml = module_pair ~source ~stamp:d.describe_at s in
              let base = Filename.concat out (file_base_of_name s.kname) in
              write_file (base ^ ".nli") nli;
              write_file (base ^ ".ml") ml)
            shapes;
          if unsupported = [] then Ok warnings else Error (unsupported @ warnings))
