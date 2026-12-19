(* The (sql-queries ..) form read into a surface tree and validated against a policy item and its
   snapshot. Every refusal is one of the six sql/build-* codes at the offending node, except a write to
   a table with triggers, which is sql/policy-unparsed; a query stops at its first refusal. Names of
   tables and columns are exact; classification lookups compare lowercased, as the policy item does. *)

type family = Integer | Bit | Character | Datetime | Binary

type nty = { family : family; base : string; nullable : bool }


type table = { tname : string; cls : cls }

and cls =
  | Tenant of string
  | Owned of (string * string * table) list
  | Global
  | Global_read of string list

type col = { alias : string; table : table; cname : string; cty : nty }

type value =
  | Col of col
  | Param of string
  | Text of string * nty
  | Int of int32
  | Null
  | Now
  | New of string
  | Login_id

type cmp = Eq | Ne | Lt | Le | Gt | Ge

type pred =
  | Cmp of cmp * value * value
  | Is_null of value
  | Not_null of value
  | In of value * value list
  | And of pred list
  | Or of pred list
  | Not of pred
  | Exists of source * pred option

and source = { first : string * table; joins : join list }
and join = { kind : [ `Inner | `Left ]; jalias : string; jtable : table; on : col * col }

type expr = E_col of col | E_int of int32 | E_max of col | E_min of col
type item = { field : string; expr : expr }
type dir = Asc | Desc

type written = col * value * (string * table) option

type stmt =
  | Select of { distinct : bool; src : source; items : item list; where : pred option; order : (dir * col) list; limit : int32 option }
  | Count of { src : source; where : pred option }
  | Insert of { alias : string; target : table; values : written list; returning : col option }
  | Insert_select of { alias : string; target : table; values : written list; src : source; where : pred option }
  | Update of { alias : string; target : table; set : written list; where : pred option; own_row : bool }
  | Delete of { alias : string; target : table; where : pred option; own_row : bool }
  | Steps of { guard : pred option; steps : (string option * stmt) list }

(* ---------- the surface tree (every node keeps its site) ---------- *)

type at = Loc.span * int list
type sname = { s : string; sat : at }
type sref = { ra : string; rc : sname; rat : at }

type sv =
  | V_param of string * at
  | V_text of string * at
  | V_int of string * at
  | V_null of at
  | V_now of at
  | V_col of sref
  | V_new of string * at
  | V_login of at

type sexpr = X_col of sref | X_int of string * at | X_max of sref * at | X_min of sref * at
type sitem = { iname : string option; ix : sexpr; iat : at }

type spred =
  | P_cmp of cmp * sv * sv * at
  | P_is_null of sv * at * bool  (* true: is-null, false: not-null *)
  | P_in of sv * sv list * at
  | P_and of spred list
  | P_or of spred list * at
  | P_not of spred
  | P_exists of ssrc * spred option * at

and ssrc = { sfrom : sdecl; sjoins : sjoin list }
and sdecl = { al : string; alat : at; tb : sname }
and sjoin = { jk : [ `Inner | `Left ]; jd : sdecl; jon : sref * sref; jat : at; onat : at }

type sstmt =
  | S_select of { distinct : at option; ssrc : ssrc; items : sitem list; swhere : spred option; order : (dir * sref) list; slimit : (string * at) option }
  | S_count of { ssrc : ssrc; swhere : spred option }
  | S_insert of { d : sdecl; svalues : (sname * sv) list; sreturning : sname option; rat_ : at option }
  | S_insert_select of { d : sdecl; svalues : (sname * sv) list; ssrc : ssrc; swhere : spred option }
  | S_update of { d : sdecl; sset : (sname * sv) list; swhere : spred option }
  | S_delete of { d : sdecl; swhere : spred option }
  | S_steps of { sguard : spred option; ssteps : ((string * at) option * sstmt * at) list }

type squery = { qname : string; qat : at; qallows : (string * string) list; st : sstmt; stat : at }
(* [perrs]: the refusals of the queries that did not parse (and of repeated names); the other queries are
   still validated, and [validate] reports both *)
type form = { pmod : string; ppol : string; pat : at; principal : (string * at) option; queries : squery list; perrs : Diag.t list }

type plogin = { ltable : string; lkey : string; lkey_ty : nty; lmatch : (string * string * nty) list; lreq : (string * int32) list }
type pside = { login : plogin option; staff : (string * string * nty) list; minted : string option; key : nty option }

type checked = {
  q_side : pside option;
  q_name : string;
  q_at : at;
  q_stmt : stmt;
  q_params : (string * string * nty) list;
  q_row : (string * nty) list;
  q_allows : (string * string) list;
}

(* ---------- diagnostics ---------- *)

exception Refuse of Diag.t

let hint = function
  | "sql/build-policy" -> "name the import's module and the policy item"
  | "sql/build-duplicate" -> "rename or merge"
  | "sql/build-shape" -> "write the clause as the sql-queries grammar writes it (nl vocab)"
  | "sql/build-type" -> "use a column of that type, or hand text"
  | "sql/build-table" -> "classify the table, or use hand text"
  | "sql/build-shadowed" -> "move the (open ..) or the definition below the sql-queries form, or rename it"
  | _ -> "write what the policy allows"

(* [fix]: the hint of this refusal when the code's one text would not say how to fix it *)
let diag ?fix code ((span, path) : at) msg =
  let code = "sql/build-" ^ code in
  Diag.make ~code ~span ~path
    ~fixes:[ { Diag.title = Option.value fix ~default:(hint code); applicability = Hint; kind = None; cls = Local; edits = [] } ]
    ("sql-queries: " ^ msg)

let fail ?fix code at msg = raise (Refuse (diag ?fix code at msg))
let fails ?fix code at fmt = Printf.ksprintf (fail ?fix code at) fmt

(* an exception other than a refusal is a bug in nl, never a verdict *)
let ice ((span, path) : Loc.span * int list) what e =
  Diag.make ~code:"internal/ice" ~span ~path (Printf.sprintf "sql-queries %s: an unexpected exception: %s" what (Printexc.to_string e))

let lc = String.lowercase_ascii
let site (s : Sexp.t) : at = (s.span, s.path)
let where_ (at : at) = let sp = fst at in Printf.sprintf "%d:%d" sp.start.line sp.start.col

(* ---------- the parser ---------- *)

let head (s : Sexp.t) = match s.node with List (Paren, { node = Atom (Ident, h); _ } :: _) -> Some h | _ -> None
let args (s : Sexp.t) = match s.node with List (Paren, _ :: a) -> a | _ -> []
let is_form s = head s = Some "sql-queries"
let unsupported_heads = [ "like"; "page"; "offset"; "fetch"; "group-by"; "having"; "union"; "case"; "cast" ]
let describe (s : Sexp.t) = match head s, s.node with Some h, _ -> h | None, Atom (_, a) -> a | None, List _ -> "this form"

let refuse_unsupported (s : Sexp.t) =
  match head s with Some h when List.mem h unsupported_heads -> fails "shape" (site s) "%s is not supported" h | _ -> ()

(* an nl identifier as the grammar's names use them: lowercase kebab, so it maps to a placeholder and a field *)
let ident ctx (s : Sexp.t) =
  match s.node with
  | Atom (Ident, n)
    when n <> "" && n.[0] >= 'a' && n.[0] <= 'z'
         && String.for_all (function 'a' .. 'z' | '0' .. '9' | '-' | '_' -> true | _ -> false) n ->
      n
  | _ -> fails "shape" (site s) "%s: expected a lowercase identifier, found %s" ctx (describe s)

let str ctx (s : Sexp.t) =
  match s.node with
  | Atom (String, l) -> ( match Sexp.string_value l with Some v -> v | None -> fails "shape" (site s) "%s: a malformed string" ctx)
  | _ -> fails "shape" (site s) "%s: expected a string literal, found %s" ctx (describe s)

let sname ctx s = { s = str ctx s; sat = site s }

let int_atom ctx (s : Sexp.t) =
  match s.node with
  | Atom (Int, n)
    when n <> "" && String.for_all (function '0' .. '9' -> true | _ -> false) n ->
      n
  | Atom (Int, n) when String.starts_with ~prefix:"-" n -> fail "shape" (site s) "a negative constant is not supported: pass it as (param ..)"
  | _ -> fails "shape" (site s) "%s: expected a decimal integer, found %s" ctx (describe s)

let arity (s : Sexp.t) h n = if List.length (args s) <> n then fails "shape" (site s) "%s takes %d argument%s" h n (if n = 1 then "" else "s")

(* the one argument of a form [(h x)] *)
let one (s : Sexp.t) h = match args s with [ x ] -> x | _ -> fails "shape" (site s) "%s takes 1 argument" h

let sref (s : Sexp.t) =
  match head s, args s with
  | Some "col", [ a; c ] -> { ra = ident "col" a; rc = sname "col" c; rat = site s }
  | _ -> fails "shape" (site s) "expected (col ALIAS \"column\"), found %s" (describe s)

let value (s : Sexp.t) =
  refuse_unsupported s;
  match s.node, head s with
  | Atom (Int, _), _ -> V_int (int_atom "an integer" s, site s)
  | Atom (Ident, "null"), _ -> V_null (site s)
  | _, Some "param" -> V_param (ident "param" (one s "param"), site s)
  | _, Some "text" -> V_text (str "text" (one s "text"), site s)
  | _, Some "now" -> arity s "now" 0; V_now (site s)
  | _, Some "col" -> V_col (sref s)
  | _, Some "new" -> V_new (ident "new" (one s "new"), site s)
  | _, Some "login-id" -> arity s "login-id" 0; V_login (site s)
  | _ -> fails "shape" (site s) "%s is no value here (param, text, an integer, null, now, col, new, login-id)" (describe s)

let decl ctx (a : Sexp.t) (t : Sexp.t) = { al = ident ctx a; alat = site a; tb = sname ctx t }

let out_of_place ctx (x : Sexp.t) =
  refuse_unsupported x;
  fails "shape" (site x) "%s is out of place in %s" (describe x) ctx

let rec pred (s : Sexp.t) =
  refuse_unsupported s;
  let a = args s in
  let cmp c = match a with [ x; y ] -> P_cmp (c, value x, value y, site s) | _ -> fails "shape" (site s) "%s takes two values" (describe s) in
  match head s with
  | Some "=" -> cmp Eq
  | Some "<>" -> cmp Ne
  | Some "<" -> cmp Lt
  | Some "<=" -> cmp Le
  | Some ">" -> cmp Gt
  | Some ">=" -> cmp Ge
  | Some ("is-null" | "not-null" as h) -> P_is_null (value (one s h), site s, h = "is-null")
  | Some "in" -> ( match a with v :: (_ :: _ as l) -> P_in (value v, List.map value l, site s) | _ -> fail "shape" (site s) "in takes a value and one or more values")
  | Some "and" when a <> [] -> P_and (List.map pred a)
  | Some "or" when a <> [] -> P_or (List.map pred a, site s)
  | Some "not" -> P_not (pred (one s "not"))
  | Some "exists" -> (
      match a with
      | f :: rest ->
          let src, rest = source "exists" f rest in
          let w = match rest with [] -> None | [ x ] when head x = Some "where" -> Some (where_clause x) | x :: _ -> out_of_place "exists" x in
          P_exists (src, w, site s)
      | [] -> fail "shape" (site s) "exists takes (from ..), joins and a where")
  | _ -> fails "shape" (site s) "%s is no predicate here (= <> < <= > >= is-null not-null in and or not exists)" (describe s)

and where_clause (x : Sexp.t) = pred (one x "where")

(* (from A "t") then joins *)
and source ctx (f : Sexp.t) rest =
  let sfrom = match head f, args f with Some "from", [ a; t ] -> decl "from" a t | _ -> fails "shape" (site f) "%s starts with (from ALIAS \"table\"), found %s" ctx (describe f) in
  let rec joins = function
    | (j : Sexp.t) :: r when head j = Some "join" || head j = Some "left-join" -> (
        match args j with
        | [ a; t; on ] ->
            let jon =
              match head on, args on with
              | Some "on", [ x; y ] -> (sref x, sref y)
              | _ -> fails "shape" (site on) "a join's condition is (on (col A \"c\") (col B \"c\"))"
            in
            let js, r = joins r in
            ({ jk = (if head j = Some "join" then `Inner else `Left); jd = decl "join" a t; jon; jat = site j; onat = site on } :: js, r)
        | _ -> fails "shape" (site j) "(%s ALIAS \"table\" (on (col ..) (col ..)))" (describe j))
    | r -> ([], r)
  in
  let sjoins, rest = joins rest in
  ({ sfrom; sjoins }, rest)

let take h = function (x : Sexp.t) :: r when head x = Some h -> (Some x, r) | l -> (None, l)
let finish ctx = function [] -> () | x :: _ -> out_of_place ctx x
let opt_where ctx l = let w, r = take "where" l in (Option.map where_clause w, r, ctx)

let item (s : Sexp.t) =
  let expr (e : Sexp.t) =
    match e.node, head e with
    | Atom (Int, _), _ -> X_int (int_atom "an item" e, site e)
    | _, Some "col" -> X_col (sref e)
    | _, Some "max" -> X_max (sref (one e "max"), site e)
    | _, Some "min" -> X_min (sref (one e "min"), site e)
    | _ -> refuse_unsupported e; fails "shape" (site e) "%s is no item expression (col, an integer, max, min)" (describe e)
  in
  match head s, args s with
  | Some "col", _ -> { iname = None; ix = X_col (sref s); iat = site s }
  | Some "as", [ n; e ] -> { iname = Some (ident "as" n); ix = expr e; iat = site s }
  | _ -> fails "shape" (site s) "an item is (col A \"c\") or (as NAME expr), found %s" (describe s)

let assigns ctx at (l : Sexp.t list) =
  if l = [] then fails "shape" at "%s: at least one (\"column\" value)" ctx;
  List.map
    (fun (x : Sexp.t) ->
      match x.node with
      | List (Paren, [ c; v ]) -> (sname ctx c, value v)
      | _ -> fails "shape" (site x) "%s: expected (\"column\" value), found %s" ctx (describe x))
    l

let rec stmt ~in_steps (s : Sexp.t) =
  refuse_unsupported s;
  let a = args s in
  match head s, a with
  | Some "select", rest ->
      let dist, rest = take "distinct" rest in
      Option.iter (fun d -> arity d "distinct" 0) dist;
      let f, rest = match rest with f :: r -> (f, r) | [] -> fail "shape" (site s) "select needs (from ALIAS \"table\")" in
      let ssrc, rest = source "select" f rest in
      let cols, rest = take "columns" rest in
      let items = match cols with Some c when args c <> [] -> List.map item (args c) | _ -> fail "shape" (site s) "select needs (columns item+) after its joins" in
      let swhere, rest, _ = opt_where "select" rest in
      let ob, rest = take "order-by" rest in
      let order =
        match ob with
        | None -> []
        | Some o when args o = [] -> fail "shape" (site o) "order-by takes (asc (col ..)) or (desc (col ..))"
        | Some o ->
            List.map
              (fun (x : Sexp.t) ->
                match head x, args x with
                | Some "asc", [ c ] -> (Asc, sref c)
                | Some "desc", [ c ] -> (Desc, sref c)
                | _ -> fails "shape" (site x) "order-by takes (asc (col ..)) or (desc (col ..)), found %s" (describe x))
              (args o)
      in
      let lim, rest = take "limit" rest in
      let slimit = Option.map (fun l -> (int_atom "limit" (one l "limit"), site l)) lim in
      finish "select" rest;
      S_select { distinct = Option.map site dist; ssrc; items; swhere; order; slimit }
  | Some "count", f :: rest ->
      let ssrc, rest = source "count" f rest in
      let swhere, rest, _ = opt_where "count" rest in
      finish "count" rest;
      S_count { ssrc; swhere }
  | Some "insert", al :: t :: rest ->
      let d = decl "insert" al t in
      let vs, rest = take "values" rest in
      let svalues = match vs with Some v -> assigns "values" (site v) (args v) | None -> fail "shape" (site s) "insert needs (values (\"column\" value)+)" in
      let r, rest = take "returning" rest in
      let sreturning = Option.map (fun r -> sname "returning" (one r "returning")) r in
      finish "insert" rest;
      S_insert { d; svalues; sreturning; rat_ = Option.map site r }
  | Some "update", al :: t :: rest ->
      let d = decl "update" al t in
      let st, rest = take "set" rest in
      let sset = match st with Some v -> assigns "set" (site v) (args v) | None -> fail "shape" (site s) "update needs (set (\"column\" value)+)" in
      let swhere, rest, _ = opt_where "update" rest in
      finish "update" rest;
      S_update { d; sset; swhere }
  | Some "delete", al :: t :: rest ->
      let d = decl "delete" al t in
      let swhere, rest, _ = opt_where "delete" rest in
      finish "delete" rest;
      S_delete { d; swhere }
  | Some "insert-select", al :: t :: vs :: f :: rest when in_steps ->
      let d = decl "insert-select" al t in
      let svalues = match vs.node with List (Paren, l) when head vs = None -> assigns "insert-select" (site vs) l | _ -> fail "shape" (site vs) "insert-select lists ((\"column\" value)+)" in
      let ssrc, rest = source "insert-select" f rest in
      let swhere, rest, _ = opt_where "insert-select" rest in
      finish "insert-select" rest;
      S_insert_select { d; svalues; ssrc; swhere }
  | Some "insert-select", _ when not in_steps -> fail "shape" (site s) "insert-select is a step of (steps ..)"
  | Some "steps", rest when not in_steps -> steps s rest
  | Some ("count" | "insert" | "update" | "delete" | "insert-select" | "steps" as h), _ -> fails "shape" (site s) "%s is malformed here; see the sql-queries grammar" h
  | _ -> fails "shape" (site s) "%s is no statement here" (describe s)

and steps s rest =
  let g, rest = take "guard" rest in
  let sguard = Option.map (fun g -> pred (one g "guard")) g in
  if rest = [] then fail "shape" (site s) "steps takes one step or more";
  let step (x : Sexp.t) =
    match head x, args x with
    | Some "as", [ n; i ] when head i = Some "insert" -> (Some (ident "as" n, site n), stmt ~in_steps:true i, site x)
    | Some "as", _ -> fail "shape" (site x) "(as NAME (insert .. (returning \"column\")))"
    | Some ("insert" | "update" | "delete" | "insert-select"), _ -> (None, stmt ~in_steps:true x, site x)
    | _ -> refuse_unsupported x; fails "shape" (site x) "%s is no step (insert, update, delete, insert-select, as)" (describe x)
  in
  S_steps { sguard; ssteps = List.map step rest }

let query (s : Sexp.t) =
  match head s, args s with
  | Some "query", n :: rest -> (
      let qname = ident "query" n in
      let allows, rest = List.partition (fun x -> head x = Some "lint-allow") rest in
      let qallows =
        List.map
          (fun (x : Sexp.t) ->
            match args x with
            | [ l; r ] -> (ident "lint-allow" l, str "lint-allow" r)
            | _ -> fail "shape" (site x) "(lint-allow NAME \"reason\")")
          allows
      in
      match rest with
      | [ st ] -> { qname; qat = site s; qallows; st = stmt ~in_steps:false st; stat = site st }
      | [] -> fails "shape" (site s) "query %s has no statement" qname
      | _ :: x :: _ -> fails "shape" (site x) "query %s holds one statement" qname)
  | _ -> fails "shape" (site s) "%s is no clause of sql-queries: (query NAME statement)" (describe s)

(* one wording wherever the form is not at the top level (a module, macro output, an expression); the
   message names the form once *)
let top_level_only (s : Sexp.t) =
  let span, path = site s in
  Diag.make ~code:"sql/build-shape" ~span ~path
    ~fixes:[ { Diag.title = hint "sql/build-shape"; applicability = Hint; kind = None; cls = Local; edits = [] } ]
    "sql-queries is a top-level form: move it out of its module or expression"

(* two (query ..) of one name, in one form or in two forms of a file *)
let duplicate_query name ~first at = diag "duplicate" at (Printf.sprintf "query %s is defined twice; the first is at %s" name (where_ first))

let parse_ ~top (s : Sexp.t) =
  let one f = try Ok (f ()) with Refuse d -> Error [ d ] in
  if not top then Error [ top_level_only s ]
  else
    match args s with
    | ({ node = Atom (Ident, p); _ } as pa) :: rest -> (
        let policy =
          one (fun () ->
              match String.rindex_opt p '.' with
              | Some i when i > 0 && i < String.length p - 1 && p.[0] >= 'A' && p.[0] <= 'Z' -> (String.sub p 0 i, String.sub p (i + 1) (String.length p - i - 1))
              | _ -> fails "shape" (site pa) "%s: the policy is IMPORT.NAME (Notes-db.notes)" p)
        in
        let pr, rest = take "principal" rest in
        let principal =
          one (fun () ->
              Option.map
                (fun (x : Sexp.t) ->
                  match args x with
                  | [ { node = Atom (Ident, m); _ } ] when m <> "" && m.[0] >= 'A' && m.[0] <= 'Z' && not (String.contains m '.') -> (m, site x)
                  | _ -> fail "shape" (site x) "(principal Module): the module the expander writes")
                pr)
        in
        let qs = List.map (fun q -> one (fun () -> query q)) rest in
        let qerrs = List.concat_map (function Error ds -> ds | Ok _ -> []) qs in
        let errs = List.concat_map (function Error ds -> ds | Ok _ -> []) [ Result.map (fun _ -> ()) policy; Result.map (fun _ -> ()) principal ] in
        let qs = List.filter_map Result.to_option qs in
        let dups =
          snd
            (List.fold_left
               (fun (seen, acc) q ->
                 match List.assoc_opt q.qname seen with
                 | Some first -> (seen, acc @ [ duplicate_query q.qname ~first q.qat ])
                 | None -> ((q.qname, q.qat) :: seen, acc))
               ([], []) qs)
        in
        let errs = errs @ if rest = [] then [ diag "shape" (site s) "sql-queries needs one (query NAME statement) or more" ] else [] in
        match errs, policy, principal with
        | [], Ok (pmod, ppol), Ok principal ->
            (* a repeated name keeps its first query only *)
            let qs = snd (List.fold_left (fun (seen, acc) q -> if List.mem q.qname seen then (seen, acc) else (q.qname :: seen, acc @ [ q ])) ([], []) qs) in
            Ok { pmod; ppol; pat = site pa; principal; queries = qs; perrs = qerrs @ dups }
        | _ -> Error (errs @ qerrs @ dups))
    | _ -> Error [ diag "shape" (site s) "(sql-queries IMPORT.POLICY (principal Module)? (query NAME statement)+)" ]

let parse ?(top = true) (s : Sexp.t) = try parse_ ~top s with e -> Error [ ice (site s) "form" e ]

let policy_ref f = (f.pmod, f.ppol, fst f.pat, snd f.pat)
let query_names f = List.map (fun q -> (q.qname, q.qat)) f.queries
let principal_module f = Option.map fst f.principal
let principal_site f = f.principal
let parse_errors f = f.perrs

(* the module of a (principal M) clause is written once per file *)
let duplicate_principal m ~first at =
  diag "duplicate" at (Printf.sprintf "(principal %s): an earlier sql-queries form of this file writes the module %s (at %s): name another module" m m (where_ first))

(* the only value validate takes; made by load alone *)
type loaded = { l_pol : Sql_policy_item.t; l_sc : Sql_schema.t }

let loaded_policy l = l.l_pol

let loaded_schema l = l.l_sc

let load f (p : Sql_policy_item.t) =
  let bad (d : Diag.t) = Error [ diag "policy" f.pat (Printf.sprintf "policy %s does not load: %s: %s" p.name d.code d.message) ] in
  try
    match Sql_policy_item.load p with
    | Error d -> bad d
    | Ok sc -> ( match Sql_policy_item.validate p sc with [] -> Ok { l_pol = p; l_sc = sc } | d :: _ -> bad d)
  with e -> Error [ ice f.pat ("policy " ^ p.name) e ]

(* ---------- validation ---------- *)

module I = Sql_policy_item
module S = Sql_schema

let family_of = function
  | "tinyint" | "smallint" | "int" | "bigint" -> Some Integer
  | "bit" -> Some Bit
  | "char" | "varchar" | "nchar" | "nvarchar" -> Some Character
  | "date" | "datetime" | "datetime2" | "smalldatetime" | "datetimeoffset" | "time" -> Some Datetime
  | "binary" | "varbinary" -> Some Binary
  | _ -> None

let family_name = function Integer -> "integer" | Bit -> "bit" | Character -> "character" | Datetime -> "date/time" | Binary -> "binary"
let base_of ty = lc (String.trim (match String.index_opt ty '(' with Some i -> String.sub ty 0 i | None -> ty))

(* the printed-name rule of the text checker; at most 128 characters, SQL Server's identifier limit *)
let max_name = 128
let printable_name n =
  n <> "" && String.length n <= max_name && (match n.[0] with 'A' .. 'Z' | 'a' .. 'z' | '_' -> true | _ -> false)
  && String.for_all (function 'A' .. 'Z' | 'a' .. 'z' | '0' .. '9' | '_' -> true | _ -> false) n

(* a name the generated items use as a record field: the parser's own rule, run on a one-field record
   (Core_parse.field refuses `mutable` as a field with attributes; the reader reads true and false as
   literals) *)
let nl_field n =
  let saved = !Core_parse.idpaths in
  let ok =
    match Reader.read_string ~file:"<sql-queries field>" (Printf.sprintf "(%s : int (key \"k\"))" n) with
    | { tops = [ t ]; diags = []; _ } -> ( match Core_parse.field t.form with _ -> true | exception Core_parse.Fail _ -> false)
    | _ -> false
  in
  Core_parse.idpaths := saved;
  ok

let not_a_field what n = Printf.sprintf "%s: %s cannot be a field name in nl (a keyword or literal): rename it" what n

(* the locals and placeholders the printer declares itself: @principal, @target, @k<N>, the count locals
   @_c<N> and the identity locals @_new, @_new<N> (lowercased) *)
let builder_name p =
  let digits_after pre = String.length p > String.length pre && String.starts_with ~prefix:pre p
    && String.for_all (function '0' .. '9' -> true | _ -> false) (String.sub p (String.length pre) (String.length p - String.length pre)) in
  p = "principal" || p = "target" || p = "_new" || digits_after "k" || digits_after "_c" || digits_after "_new"
  (* @p<N> is the runtime's positional rewrite (Mssql.text-of, Sql_check) *)
  || digits_after "p"

(* the values a built query's runner names unqualified (Sql_build_expand.query_text): a Who field, a
   local of the runner, would capture one (lowercased, after - to _) *)
let generated_name p =
  List.mem p [ "fetch"; "run" ]
  || List.exists
       (fun c -> List.exists (fun suf -> p = "by_" ^ c ^ suf) [ ""; "_in"; "_in_to_sql"; "_in_sql_types" ])
       [ "login"; "staff"; "minted"; "none" ]

(* every name the printer may emit, spelled by the form or taken from the policy and snapshot *)
let name_ok pol at what n =
  if not (printable_name n) then
    if String.length n > max_name then fails "policy" at "policy %s: the name %s.. (%s) is longer than 128 characters" pol (String.sub n 0 16) what
    else fails "policy" at "policy %s: the name %s (%s) is outside the printed-name rule [A-Za-z_][A-Za-z0-9_]*" pol n what

(* lowercased column names; [lstaff]: the login table's match columns as the text checker protects them
   (Sql_policy_item.match_cols: the login and the staff clause's) *)
type login = { ltable : string; lpc : string; lmatch : string list; lreq : string list; lstaff : string list }

let login_record (pol : I.t) =
  List.find_map
    (fun (c : I.clause) ->
      match c.c with
      | I.Login { table; principal; matches; requires } ->
          Some
            { ltable = lc table; lpc = lc principal; lmatch = List.map (fun (c, _) -> lc c) matches; lreq = List.map (fun (c, _) -> lc c) requires;
              lstaff = (match I.match_cols pol with Some (_, cs) -> cs | None -> []) }
      | _ -> None)
    pol.clauses

let login_protected l = Option.map (fun r -> (r.ltable, List.sort_uniq compare ((r.lpc :: r.lmatch) @ r.lreq @ r.lstaff))) (login_record l.l_pol)

type env = {
  pol : I.t;
  sc : S.t;
  file : string;
  has_principal : bool;
  login : login option;
  reserved : string list;  (* lowercased placeholder names without @ *)
  pbase : string option;  (* the principal key's base type: the login principal column's, else the owner columns' *)
  side : pside option;  (* the printer's principal input, snapshot spellings *)
  classes : (string, table) Hashtbl.t;
}

let clause_tables pol f = List.filter_map (fun (c : I.clause) -> f c.c) pol.I.clauses

(* a resolved column: [fam] None is an unsupported type *)
type rcol = { r_alias : string; r_table : table; r_st : S.table; r_col : S.column; fam : family option; base : string; left : bool; at_ : at }

let to_col c =
  match c.fam with
  | Some family -> { alias = c.r_alias; table = c.r_table; cname = c.r_col.cname; cty = { family; base = c.base; nullable = c.r_col.null } }
  | None -> fails "type" c.at_ "(col %s) meets %s.%s (%s): %s columns are not supported" c.r_alias c.r_table.tname c.r_col.cname c.base c.base

let cname c = c.r_table.tname ^ "." ^ c.r_col.cname

let snapshot_table env (n : sname) =
  match List.find_opt (fun (t : S.table) -> t.tname = n.s) env.sc.tables with
  | Some t when printable_name t.tname -> t
  | Some _ -> fails "shape" n.sat "table %s: a printed name is [A-Za-z_][A-Za-z0-9_]*, at most 128 characters" n.s
  | None -> fails "shape" n.sat "no table %s (names are exact) in %s" n.s env.file

(* the class of a snapshot table: tenant or owned wins over global-read; link is owned, all vias *)
let rec classify env ~seen at (t : S.table) : table =
  match Hashtbl.find_opt env.classes t.tname with
  | Some x -> x
  | None ->
      if List.mem t.tname seen then fails "policy" at "policy %s: the owned chain of %s is a cycle" env.pol.name t.tname;
      let l = lc t.tname in
      let some f = clause_tables env.pol f in
      let exact c = match S.column t c with Some x -> x.cname | None -> c in
      let cls =
        match
          ( some (function I.Tenant (t', c) when t' = l -> Some c | _ -> None),
            some (function I.Owned (t', v) when t' = l -> Some v | _ -> None),
            some (function I.Global { table; _ } when table = l -> Some () | _ -> None),
            some (function I.Global_read { table; columns; _ } when table = l -> Some columns | _ -> None) )
        with
        | c :: _, _, _, _ ->
            let o = exact c in
            name_ok env.pol.name at ("tenant " ^ t.tname ^ " owner column") o;
            Tenant o
        | [], vias :: _, _, _ ->
            Owned
              (List.map
                 (fun (v, parent) ->
                   match
                     ( List.find_opt (fun (fk : S.fk) -> List.map lc fk.fcols = [ v ] && lc fk.ftable = parent && List.length fk.frefcols = 1) t.fks,
                       S.find_table env.sc parent )
                   with
                   | Some { fcols = [ fc ]; frefcols = [ rc ]; _ }, Some pt ->
                       name_ok env.pol.name at ("owned " ^ t.tname ^ " via") fc;
                       name_ok env.pol.name at ("owned " ^ t.tname ^ " parent") pt.tname;
                       name_ok env.pol.name at ("owned " ^ t.tname ^ " parent key") rc;
                       let parent = classify env ~seen:(t.tname :: seen) at pt in
                       (* owned-of-owned is not supported *)
                       (match parent.cls with
                        | Tenant _ -> ()
                        | Owned _ ->
                            fails "table" at "table %s is owned through %s, which is itself owned: owned-of-owned is not supported" t.tname pt.tname
                        | Global | Global_read _ ->
                            (* a global or global-read parent owns nothing *)
                            fails "table" at "table %s is owned through %s, which is not a tenant table: not supported" t.tname pt.tname);
                       (fc, rc, parent)
                   | _ -> fails "policy" at "policy %s: the via %s of %s is no one-column FK to %s" env.pol.name v t.tname parent)
                 vias)
        | [], [], _ :: _, _ -> Global
        | [], [], [], cols :: _ -> Global_read cols
        | [], [], [], [] -> fails "table" at "table %s is not classified in policy %s: add a tenant, owned, global or global-read clause" t.tname env.pol.name
      in
      let x = { tname = t.tname; cls } in
      Hashtbl.replace env.classes t.tname x;
      x

let class_name = function Tenant _ -> "tenant" | Owned _ -> "owned" | Global -> "global" | Global_read _ -> "global-read"

(* the form against its policy: its tables, columns and the Who fields' types *)
let form_env (pol : I.t) (sc : S.t) f =
  let find g = List.find_map (fun (c : I.clause) -> g c.c) pol.clauses in
  let login = find (function I.Login { table; principal; matches; requires } -> Some (table, principal, matches, requires) | _ -> None) in
  let staff = find (function I.Staff_clause { param; _ } -> Some param | _ -> None) in
  let minted = find (function I.Principal_param { param; _ } -> Some param | _ -> None) in
  let bare p = if String.length p > 0 && p.[0] = '@' then String.sub p 1 (String.length p - 1) else p in
  (match f.principal, login, staff, minted with
   | None, Some _, _, _ -> fails "policy" f.pat "policy %s has a login clause: add (principal ..) to name the Who module" pol.name
   | None, None, _, Some _ -> fails "policy" f.pat "policy %s has a principal clause: add (principal ..) to name the Who module" pol.name
   | Some (_, at), None, None, None -> fails "policy" at "policy %s has no login, staff or principal clause: remove (principal ..)" pol.name
   | _ -> ());
  let lfields = match login with Some (_, _, m, _) -> List.map (fun (_, p) -> bare p) m | None -> [] in
  let phs = lfields @ List.map bare (Option.to_list staff @ Option.to_list minted) in
  (* a placeholder refusal says to rename the placeholder, which is the policy's *)
  let rename_ph p = Printf.sprintf "rename the placeholder @%s in the policy (its login, staff or principal clause)" p in
  List.iter (fun p -> if String.length p >= max_name then fails ~fix:(rename_ph (String.sub p 0 16 ^ "..")) "policy" f.pat "policy %s: the placeholder @%s.. is longer than 128 characters" pol.name (String.sub p 0 16)) phs;
  List.iter
    (fun p ->
      if not (printable_name p) then fails ~fix:(rename_ph p) "policy" f.pat "policy %s: the placeholder @%s is outside the printed-name rule [A-Za-z_][A-Za-z0-9_]*" pol.name p;
      if builder_name (lc p) then fails ~fix:(rename_ph p) "policy" f.pat "policy %s: the placeholder @%s is the builder's (@principal, @target, @k<N>, @_c<N>, @_new<N>, @p<N>)" pol.name p;
      if generated_name (lc p) then fails ~fix:(rename_ph p) "policy" f.pat "policy %s: the placeholder @%s is a name of the generated runner (by-CASE.., fetch, run): rename it" pol.name p;
      if not (nl_field p) then fails "shape" f.pat "policy %s: the placeholder @%s: %s" pol.name p (not_a_field "its Who field" p))
    phs;
  let staff_fields = if staff = None then [] else lfields @ List.map bare (Option.to_list staff) @ [ "target" ] in
  List.iter
    (fun l ->
      match List.find_opt (fun x -> List.length (List.filter (( = ) x) l) > 1) l with
      | Some x -> fails "policy" f.pat "policy %s: the Who field %s comes from two placeholders" pol.name x
      | None -> ())
    [ lfields; staff_fields ];
  (* the login table and every column of it the printer names *)
  let staff_cols = Option.value ~default:[] (find (function I.Staff_clause { matches; _ } -> Some (List.map fst matches) | _ -> None)) in
  (match login with
   | Some (t, pc, m, r) -> (
       match S.find_table sc t with
       | Some tb ->
           name_ok pol.name f.pat "the login table" tb.tname;
           List.iter
             (fun c -> match S.column tb c with Some x -> name_ok pol.name f.pat ("a column of login table " ^ tb.tname) x.cname | None -> ())
             ((pc :: List.map fst m) @ List.map fst r @ staff_cols)
       | None -> ())
   | None -> ());
  let tenant_bases =
    List.sort_uniq compare
      (List.filter_map
         (fun (c : I.clause) ->
           match c.c with
           | I.Tenant (t, o) -> Option.map (fun (x : S.column) -> base_of x.ctype) (Option.bind (S.find_table sc t) (fun tb -> S.column tb o))
           | _ -> None)
         pol.clauses)
  in
  let pbase =
    match login with
    | Some (t, pc, _, _) -> Option.map (fun (x : S.column) -> base_of x.ctype) (Option.bind (S.find_table sc t) (fun tb -> S.column tb pc))
    | None -> (
        match tenant_bases with
        | [] -> None
        | [ b ] -> Some b
        | _ -> fails "policy" f.pat "policy %s: the owner columns have two types (%s) and no login column says which the principal is" pol.name (String.concat ", " tenant_bases))
  in
  (match login with
   | Some (t, _, m, _) ->
       List.iter
         (fun (c, p) ->
           match Option.bind (S.find_table sc t) (fun tb -> S.column tb c) with
           | Some col when (match family_of (base_of col.ctype) with Some (Character | Integer) -> true | _ -> false) -> ()
           | Some col -> fails "policy" f.pat "policy %s: the login match %s (%s) is %s: a login field is character or integer" pol.name c p col.ctype
           | None -> ())
         m
   | None -> ());
  (* every text of a login or staff case reads the login table, which the text checker refuses
     unless the policy classifies it (tenant, owned, global or global-read) *)
  (match login with
   | Some (t, _, _, _)
     when not
            (List.exists
               (fun (c : I.clause) ->
                 match c.c with
                 | I.Tenant (x, _) | I.Owned (x, _) | I.Global { table = x; _ } | I.Global_read { table = x; _ } -> lc x = lc t
                 | _ -> false)
               pol.clauses) ->
       fails ~fix:(Printf.sprintf "classify the login table %s in the policy: a (tenant \"%s\" ..), (global \"%s\" ..) or another class clause" t t t) "policy" f.pat "policy %s: the login table %s is not classified: add (tenant \"%s\" ..) or another class for it" pol.name t t
   | _ -> ());
  (* the principal side with snapshot spellings; a require is printed as a decimal literal *)
  let lcol t c =
    match Option.bind (S.find_table sc t) (fun tb -> Option.map (fun x -> (tb, x)) (S.column tb c)) with
    | Some ((tb : S.table), (x : S.column)) ->
        let base = base_of x.ctype in
        let family = match family_of base with Some fam -> fam | None -> fails "policy" f.pat "policy %s: the login column %s is %s: not supported" pol.name x.cname x.ctype in
        (tb.tname, x.cname, { family; base; nullable = x.null })
    | None -> fails "policy" f.pat "policy %s: the login table %s has no column %s" pol.name t c
  in
  let side =
    if f.principal = None then None
    else
      let plogin =
        Option.map
          (fun (t, pc, m, r) ->
            let ltable, lkey, lkey_ty = lcol t pc in
            let lreq =
              List.map
                (fun (c, (v : I.lit)) ->
                  let _, cn, _ = lcol t c in
                  match v with
                  | I.Int n when n >= 0 && n <= Int32.to_int Int32.max_int -> (cn, Int32.of_int n)
                  | _ -> fails "policy" f.pat "policy %s: the login require %s is printed as a decimal 0 .. 2147483647" pol.name cn)
                r
            in
            { ltable; lkey; lkey_ty; lmatch = List.map (fun (c, p) -> let _, cn, ty = lcol t c in (cn, bare p, ty)) m; lreq })
          login
      in
      let staff =
        match find (function I.Staff_clause { matches; _ } -> Some matches | _ -> None), login with
        | Some ms, Some (t, _, _, _) -> List.map (fun (c, p) -> let _, cn, ty = lcol t c in (cn, bare p, ty)) ms
        | _ -> []
      in
      let key = Option.map (fun b -> { family = Option.value (family_of b) ~default:Character; base = b; nullable = false }) pbase in
      Some { login = plogin; staff; minted = Option.map bare minted; key }
  in
  { pol; sc; file = Filename.basename pol.schema; has_principal = f.principal <> None; side;
    login = login_record pol;
    reserved = "principal" :: "target" :: List.map lc phs; pbase; classes = Hashtbl.create 16 }

(* ---------- one query ---------- *)

(* [pnn]: assigned to a NOT NULL column somewhere (then never an option, whatever else it meets) *)
type pentry = { pat : at; mutable pty : (family * string * string) option; mutable pnull : bool; mutable pnn : bool }

type qst = {
  env : env;
  aliases : (string, at) Hashtbl.t;
  params : (string, pentry) Hashtbl.t;
  mutable porder : string list;  (* reversed *)
  mutable reads : string list;  (* lowercased tables read since the last reset (steps) *)
  mutable news : (string * (string * table * string option)) list;  (* step name -> mapped, target, returning *)
}

type scope = (string * (table * S.table * bool)) list  (* alias -> table, snapshot table, left-joined *)

let mapped n = String.map (fun c -> if c = '-' then '_' else c) n

let declare q (d : sdecl) =
  match Hashtbl.find_opt q.aliases d.al with
  | Some first -> fails "duplicate" d.alat "alias %s is defined twice; the first is at %s" d.al (where_ first)
  | None -> Hashtbl.replace q.aliases d.al d.alat

let use_table q (d : sdecl) =
  declare q d;
  let st = snapshot_table q.env d.tb in
  let t = classify q.env ~seen:[] d.tb.sat st in
  (match t.cls with
   | (Tenant _ | Owned _) when not q.env.has_principal ->
       fails "policy" d.tb.sat "table %s is %s: policy %s has no login or principal clause, so nothing owns its rows" st.tname (class_name t.cls) q.env.pol.name
   | _ -> ());
  q.reads <- lc st.tname :: q.reads;
  (t, st)

let resolve q (scope : scope) (r : sref) =
  match List.assoc_opt r.ra scope with
  | None -> fails "shape" r.rat "no alias %s here" r.ra
  | Some (t, st, left) ->
      let c = match List.find_opt (fun (c : S.column) -> c.cname = r.rc.s) st.columns with Some c -> c | None -> fails "shape" r.rat "%s has no column %s (names are exact)" st.tname r.rc.s in
      if not (printable_name c.cname) then fails "shape" r.rat "column %s: a printed name is [A-Za-z_][A-Za-z0-9_]*, at most 128 characters" c.cname;
      (match t.cls with
       | Global_read cols when not (List.mem (lc c.cname) cols) ->
           fails "table" r.rat "table %s is global-read in policy %s: global-read lists %s, not %s" st.tname q.env.pol.name (String.concat " " cols) c.cname
       | _ -> ());
      let base = base_of c.ctype in
      { r_alias = r.ra; r_table = t; r_st = st; r_col = c; fam = family_of base; base; left; at_ = r.rat }

let entry q n at =
  match Hashtbl.find_opt q.params n with
  | Some p -> p
  | None ->
      let p = { pat = at; pty = None; pnull = false; pnn = false } in
      Hashtbl.replace q.params n p;
      q.porder <- n :: q.porder;
      p

let ascii s = String.for_all (fun c -> c >= ' ' && c <= '~') s

let guard_form ~guard at name form = if guard && not (List.mem form Sql_grammar.if_safe) then fails "shape" at "%s: not allowed in a guard (if_safe)" name

type use = Assign | Compare | Listed

(* a value against the column it meets *)
let value_at q (scope : scope) ~guard ~use (c : rcol) (v : sv) : value =
  let ty () = (to_col c).cty in
  match v with
  | V_param (n, at) -> (
      match c.fam with
      | None -> fails "type" at "(param %s) meets %s (%s): %s parameters are not supported" n (cname c) c.base (if c.base = "numeric" then "decimal" else c.base)
      | Some Datetime -> fails "type" at "(param %s) meets %s (%s): date/time parameters are not supported" n (cname c) c.base
      | Some f ->
          let p = entry q n at in
          (match p.pty with
           | None -> p.pty <- Some (f, c.base, cname c)
           | Some (f', b', _) when f' = f && b' = c.base -> ()
           | Some (_, b', w) -> fails "type" at "(param %s) meets %s (%s): two types, %s at %s" n (cname c) c.base b' w);
          if use = Assign then if c.r_col.null then p.pnull <- true else p.pnn <- true;
          Param (mapped n))
  | V_text (s, at) ->
      if not (ascii s) then fails "type" at "(text ..) meets %s (%s): printable ASCII only (0x20-0x7E)" (cname c) c.base;
      if c.fam <> Some Character then fails "type" at "(text ..) meets %s (%s): a text constant meets a character column" (cname c) c.base;
      Text (s, ty ())
  | V_int (raw, at) -> (
      match Int32.of_string_opt raw with
      | None -> fails "type" at "%s meets %s (%s): out of range 0 .. 2147483647" raw (cname c) c.base
      | Some i ->
          (match c.fam with
           | Some Integer ->
               (* the column's own range; bigint is bound by the tree's 32 bits *)
               let hi = match c.base with "tinyint" -> 255l | "smallint" -> 32767l | _ -> Int32.max_int in
               let lo = match c.base with "tinyint" -> 0l | "smallint" -> -32768l | _ -> Int32.min_int in
               if i > hi || i < lo then fails "type" at "%s meets %s (%s): out of range %ld .. %ld" raw (cname c) c.base lo hi
           | Some Bit when i = 0l || i = 1l -> ()
           | _ -> fails "type" at "%s meets %s (%s): an integer meets an integer column, or bit with 0 or 1" raw (cname c) c.base);
          Int i)
  | V_null at ->
      if use <> Assign then fails "type" at "null meets %s (%s): use (is-null ..)" (cname c) c.base;
      if not c.r_col.null then fails "type" at "null meets %s (%s): the column is NOT NULL" (cname c) c.base;
      Null
  | V_now at ->
      guard_form ~guard at "now" "fn:getutcdate";
      if c.fam <> Some Datetime then fails "type" at "(now) meets %s (%s): (now) needs a date/time column" (cname c) c.base;
      Now
  | V_col r ->
      let d = resolve q scope r in
      (match c.fam, d.fam with
       | Some a, Some b when a <> b -> fails "type" r.rat "%s meets %s (%s): %s against %s" (cname d) (cname c) c.base (family_name a) (family_name b)
       | _ -> ());
      ignore (ty ());
      Col (to_col d)
  | V_new (n, at) ->
      if not (List.mem_assoc n q.news) then fails "shape" at "(new %s): no step %s before it in this steps" n n;
      if c.fam <> Some Integer then fails "type" at "(new %s) meets %s (%s): a new id meets an integer column" n (cname c) c.base;
      New (mapped n)
  | V_login at ->
      (* in a guard (a batch's) the principal is the resolved local (@principal, @target) or the
         minted key, never the scalar login row the e:sub rule is about *)
      if not q.env.has_principal then fails "shape" at "(login-id): policy %s has no principal" q.env.pol.name;
      let pbase = q.env.pbase in
      if c.fam <> Some Integer || (match pbase with Some b -> b <> c.base | None -> false) then
        fails "type" at "(login-id) meets %s (%s): the principal's key is %s" (cname c) c.base (Option.value pbase ~default:"an integer");
      Login_id

let fk_between (x : rcol) (y : rcol) =
  let one (a : rcol) (b : rcol) =
    List.exists
      (fun (fk : S.fk) -> List.map lc fk.fcols = [ lc a.r_col.cname ] && lc fk.ftable = lc b.r_st.tname && List.map lc fk.frefcols = [ lc b.r_col.cname ])
      a.r_st.fks
  in
  one x y || one y x

(* from and joins: each join's on is a one-column snapshot FK to an earlier alias of its source *)
let rec source q (outer : scope) ~guard ~write_src (s : ssrc) : source * scope =
  let enter (d : sdecl) =
    let t, st = use_table q d in
    (match t.cls with
     | Global_read _ when write_src -> fails "table" d.tb.sat "table %s is global-read in policy %s: read in select, count and exists only" st.tname q.env.pol.name
     | _ -> ());
    (t, st)
  in
  let ft, fst_ = enter s.sfrom in
  let local = ref [ (s.sfrom.al, (ft, fst_, false)) ] in
  let joins =
    List.map
      (fun (j : sjoin) ->
        if j.jk = `Left then guard_form ~guard j.jat "left-join" "join:left";
        let t, st = enter j.jd in
        let earlier = List.map fst !local in
        local := (j.jd.al, (t, st, j.jk = `Left)) :: !local;
        let x, y = j.jon in
        let mine, other =
          if x.ra = j.jd.al && List.mem y.ra earlier then (x, y)
          else if y.ra = j.jd.al && List.mem x.ra earlier then (y, x)
          else fails "shape" j.onat "the on of join %s pairs (col %s ..) with a column of an earlier alias of its source" j.jd.al j.jd.al
        in
        let sc = !local @ outer in
        let a = resolve q sc mine and b = resolve q sc other in
        if not (fk_between a b) then fails "shape" j.onat "%s = %s is no foreign key in %s" (cname a) (cname b) q.env.file;
        { kind = j.jk; jalias = j.jd.al; jtable = t; on = (to_col a, to_col b) })
      s.sjoins
  in
  ({ first = (s.sfrom.al, ft); joins }, !local @ outer)

and pred q (scope : scope) ~guard (p : spred) : pred =
  match p with
  | P_cmp (op, a, b, at) -> (
      let colside = function V_col r -> Some (resolve q scope r) | _ -> None in
      match colside a with
      | Some c ->
          let vb = value_at q scope ~guard ~use:Compare c b in
          Cmp (op, Col (to_col c), vb)
      | None -> (
          match colside b with
          | Some c ->
              let va = value_at q scope ~guard ~use:Compare c a in
              Cmp (op, va, Col (to_col c))
          | None -> (
              match a, b with
              | V_param (n, pat), _ | _, V_param (n, pat) -> fails "type" pat "(param %s) meets no column here: compare it with a column" n
              | _ -> fail "shape" at "a comparison needs a column on one side")))
  | P_is_null (v, at, isn) -> (
      let k x = if isn then Is_null x else Not_null x in
      match v with
      | V_col r -> k (Col (to_col (resolve q scope r)))
      | V_param (n, pat) -> (entry q n pat).pnull <- true; k (Param (mapped n))
      | _ -> fail "shape" at "is-null and not-null take a column or a (param ..)")
  | P_in (v, vs, at) -> (
      guard_form ~guard at "in" "e:in-list";
      match v with
      | V_col r ->
          let c = resolve q scope r in
          let vs = List.map (value_at q scope ~guard ~use:Listed c) vs in
          In (Col (to_col c), vs)
      | _ -> fail "shape" at "in: the first operand is a column")
  | P_and l -> And (List.map (pred q scope ~guard) l)
  | P_or (l, _) -> Or (List.map (pred q scope ~guard) l)
  | P_not x -> Not (pred q scope ~guard x)
  | P_exists (s, w, _) ->
      let src, inner = source q scope ~guard ~write_src:false s in
      Exists (src, Option.map (pred q inner ~guard) w)

(* a field name of the generated records: lowercase, digits, underscore; the prefixes of the internal
   input records (l- s- m-) are theirs *)
let field_ok n = n <> "" && n.[0] >= 'a' && n.[0] <= 'z' && String.for_all (function 'a' .. 'z' | '0' .. '9' | '_' -> true | _ -> false) n
let prefixed n = let m = mapped n in String.length m > 2 && List.mem (String.sub m 0 2) [ "l_"; "s_"; "m_" ]

let items q (scope : scope) (its : sitem list) =
  let row =
    List.map
      (fun (it : sitem) ->
        let named d = match it.iname with Some n -> n | None -> d in
        let readable (c : rcol) what =
          match c.fam with
          | Some Binary -> fails "type" it.iat "item %s meets %s (%s): binary columns cannot be read (the reply has no binary value)" (named c.r_col.cname) (cname c) c.base
          | Some Bit when what <> "" -> fails "type" it.iat "%s meets %s (bit): %s of a bit column is no SQL Server aggregate" what (cname c) what
          | _ -> to_col c
        in
        let field, expr, nty =
          match it.ix with
          | X_col r ->
              let c = resolve q scope r in
              let col = readable c "" in
              let f = named c.r_col.cname in
              if not (field_ok (mapped f)) then fails "shape" it.iat "column %s is no nl field name: rename the item with (as NAME ..)" c.r_col.cname;
              (f, E_col col, { col.cty with nullable = col.cty.nullable || c.left })
          | X_int (raw, at) -> (
              match Int32.of_string_opt raw with
              | Some i -> (named "", E_int i, { family = Integer; base = "int"; nullable = false })
              | None -> fails "type" at "%s: out of range -2147483648 .. 2147483647" raw)
          | X_max (r, _) -> let col = readable (resolve q scope r) "max" in (named "", E_max col, { col.cty with nullable = true })
          | X_min (r, _) -> let col = readable (resolve q scope r) "min" in (named "", E_min col, { col.cty with nullable = true })
        in
        if String.length (mapped field) > max_name then fails "shape" it.iat "item %s..: a printed name is longer than 128 characters" (String.sub field 0 16);
        if prefixed field then fails "shape" it.iat "item %s: the prefixes l-, s-, m- belong to the generated records" field;
        if not (nl_field field) then fails "shape" it.iat "%s" (not_a_field ("item " ^ field) field);
        (it, { field; expr }, nty))
      its
  in
  let agg = List.exists (fun (_, i, _) -> match i.expr with E_max _ | E_min _ -> true | _ -> false) row in
  (match List.find_opt (fun (_, i, _) -> match i.expr with E_col _ -> true | _ -> false) row with
   | Some (it, _, _) when agg -> fail "shape" it.iat "an aggregate beside a plain column: group by is not supported"
   | _ -> ());
  (* the text checker proves an aggregate select only as aggregate calls alone (q:agg-shape@stmt) *)
  (match List.find_opt (fun (_, i, _) -> match i.expr with E_int _ -> true | _ -> false) row with
   | Some (it, _, _) when agg -> fail "shape" it.iat "an aggregate select has only aggregate items: no integer item beside max or min"
   | _ -> ());
  ignore
    (List.fold_left
       (fun seen ((it : sitem), (i : item), _) ->
         let k = mapped i.field in
         match List.assoc_opt k seen with
         | Some first -> fails "duplicate" it.iat "item %s is defined twice; the first is at %s" i.field (where_ first)
         | None -> (k, it.iat) :: seen)
       [] row);
  (agg, List.map (fun (_, i, _) -> i) row, List.map (fun (_, (i : item), n) -> (i.field, n)) row)

(* the bounded-write rule of Sql_effect.restricted on the validated where: a conjunct naming a target column
   that is no comparison of a column with itself; an exists bounds nothing; an or needs every arm *)
let rec mentions a = function
  | Cmp (_, x, y) -> vm a x || vm a y
  | Is_null v | Not_null v -> vm a v
  | In (v, l) -> vm a v || List.exists (vm a) l
  | And l | Or l -> List.exists (mentions a) l
  | Not p -> mentions a p
  | Exists _ -> false

and vm a = function Col c -> c.alias = a | _ -> false

let rec self = function Cmp (_, Col x, Col y) -> x.alias = y.alias && x.cname = y.cname | Not p -> self p | _ -> false

let rec bounds a = function
  | And l -> List.exists (bounds a) l
  | Or l -> List.for_all (bounds a) l
  | Exists _ -> false
  | p -> mentions a p && not (self p)

let rec conjuncts = function And l -> List.concat_map conjuncts l | p -> [ p ]

let is_login q (st : S.table) = match q.env.login with Some l -> l.ltable = lc st.tname | None -> false

(* the login table is written only through the own-row forms, whatever its class *)
let login_write q (d : sdecl) (st : S.table) =
  fails "table" d.tb.sat "table %s is the login table in policy %s: the login table is written only as the caller's own row; sign-up stays hand text" st.tname q.env.pol.name

let target q verb (d : sdecl) =
  let t, st = use_table q d in
  (if verb = "insert" then match q.reads with _ :: r -> q.reads <- r | [] -> ());
  (match t.cls with
   | Global_read _ -> fails "table" d.tb.sat "table %s is read-only in policy %s: global-read: never written (%s)" st.tname q.env.pol.name verb
   | _ -> ());
  if verb = "insert" && is_login q st then login_write q d st;
  (t, st)

(* a written foreign key into a tenant or owned table: a (param ..) or (text ..) gets the printer's ref check;
   a (col ..) must be the parent's key, (new N) a row of the parent, (login-id) the login key. The parent's class is
   decided fail closed; the FK's names pass the printed-name rule; the parent and its key go into the tree *)
let fk_rule q verb (c : rcol) (v : value) : (string * table) option =
  let w = Printf.sprintf "%s %s" verb (cname c) in
  let into =
    List.filter_map
      (fun (fk : S.fk) ->
        match S.find_table q.env.sc fk.ftable with
        | None -> None
        | Some pt -> (
            match classify q.env ~seen:[] c.at_ pt with
            | { cls = Tenant _ | Owned _; _ } as parent -> Some (fk, pt, parent)
            | _ -> None))
      (List.filter (fun (fk : S.fk) -> List.exists (fun x -> lc x = lc c.r_col.cname) fk.fcols) c.r_st.fks)
  in
  match into with
  | [] -> None
  | _ :: _ :: _ -> fails "write" c.at_ "%s: two foreign keys into owned rows: not supported" w
  | [ (fk, pt, parent) ] -> (
      match fk.fcols, fk.frefcols with
      | [ fc ], [ key ] -> (
          List.iter (fun (what, n) -> name_ok q.env.pol.name c.at_ what n) [ ("a foreign key column", fc); ("a foreign key's table", pt.tname); ("a foreign key's referenced column", key) ];
          let bad () = fails "write" c.at_ "%s: a foreign key column takes the %s key, a (param ..), null or (new N)" w pt.tname in
          (match v with
           | Param _ | Text _ | Null -> ()
           | Col x -> if not (lc x.table.tname = lc pt.tname && lc x.cname = lc key) then bad ()
           | New n -> (
               match List.find_opt (fun (_, (m, _, _)) -> m = n) q.news with
               | Some (src, (_, t, r)) when not (lc t.tname = lc pt.tname && Option.map lc r = Some (lc key)) ->
                   fails "write" c.at_ "%s: (new %s) is a %s row, the column references %s" w src t.tname pt.tname
               | _ -> ())
           | Login_id -> ( match q.env.login with Some l when l.ltable = lc pt.tname && l.lpc = lc key -> () | _ -> bad ())
           | Int _ | Now -> bad ());
          Some (key, parent))
      | _ -> fails "write" c.at_ "%s: part of a multi-column foreign key: not supported" w)

(* the (COL value) list of an insert, insert-select or update *)
let assigns q (scope : scope) verb (t, (st : S.table)) alias (l : (sname * sv) list) =
  let seen = Hashtbl.create 8 in
  List.map
    (fun ((n : sname), v) ->
      let col = match List.find_opt (fun (c : S.column) -> c.cname = n.s) st.columns with Some c -> c | None -> fails "shape" n.sat "%s has no column %s (names are exact)" st.tname n.s in
      if not (printable_name col.cname) then fails "shape" n.sat "column %s: a printed name is [A-Za-z_][A-Za-z0-9_]*" col.cname;
      if Hashtbl.mem seen col.cname then fails "shape" n.sat "column %s twice in one %s" col.cname verb;
      Hashtbl.replace seen col.cname ();
      let base = base_of col.ctype in
      let c = { r_alias = alias; r_table = t; r_st = st; r_col = col; fam = family_of base; base; left = false; at_ = n.sat } in
      let w why = fails "write" n.sat "%s %s.%s: %s" verb st.tname col.cname why in
      let lcn = lc col.cname in
      let ins = verb <> "update" in
      if col.identity then w (if ins then "an identity column is filled by the server" else "an identity column is never set");
      (match t.cls with
       | Tenant o when lc o = lcn -> w (if ins then "the owner column is filled from the principal" else "the owner column is filled from the principal, never set")
       | Owned vias when (not ins) && List.exists (fun (v, _, _) -> lc v = lcn) vias -> w "a via column is never set"
       | _ -> ());
      (match q.env.login with
       | Some l when (not ins) && is_login q st ->
           if List.mem lcn l.lmatch then w "a match column of the login table is never set"
           else if List.mem lcn l.lstaff then w "a staff match column of the login table is never set"
           else if List.mem lcn l.lreq then w "a require column of the login table is never set"
           else if lcn = l.lpc then w "the principal column of the login table is never set"
       | _ -> ());
      let value = value_at q scope ~guard:false ~use:Assign c v in
      let fk = fk_rule q verb c value in
      (to_col c, value, fk))
    l

let complete verb (t, (st : S.table)) at (values : written list) =
  let listed n = Option.map (fun (c, v, _) -> (c, v)) (List.find_opt (fun ((c : col), _, _) -> lc c.cname = lc n) values) in
  let w c why = fails "write" at "%s %s.%s: %s" verb st.tname c why in
  (match t.cls with
   | Owned vias ->
       List.iter
         (fun (v, _, _) ->
           (* the text checker proves an inserted owned row owned, which a NULL via is not *)
           (match S.column st v with
            | Some c when c.null -> w v ("the via column " ^ v ^ " is nullable: an insert through a nullable via is not supported")
            | _ -> ());
           match listed v with Some (_, Null) | None -> w v ("the via column " ^ v ^ " needs a value") | Some _ -> ())
         vias
   | Tenant o -> (match S.column st o with Some c when c.identity -> w o "the owner column is an identity: a principal row is not inserted under a principal" | _ -> ())
   | Global | Global_read _ -> ());
  List.iter
    (fun (c : S.column) ->
      let owner = match t.cls with Tenant o -> lc o = lc c.cname | _ -> false in
      if (not c.null) && (not c.identity) && (not owner) && listed c.cname = None then
        w c.cname (Printf.sprintf "the NOT NULL column %s has no value (no column default is known)" c.cname))
    st.columns

let limit_of (raw, at) =
  match Int32.of_string_opt raw with Some i when i >= 1l -> i | _ -> fail "shape" at "limit is 1 .. 2147483647"

(* an update or delete: a bounded where, or the login table's own row with none *)
let write_where q verb (st : S.table) alias stat (where : pred option) =
  match where with
  | None ->
      if is_login q st then true
      else fails "write" stat "%s %s: no where; only the login table's own row is written without one" verb st.tname
  | Some p ->
      if not (bounds alias p) then
        if List.exists (function Or l -> List.exists (bounds alias) l | _ -> false) (conjuncts p) then
          fails "write" stat "%s %s: an or bounds the target only when every arm names a target column" verb st.tname
        else fails "write" stat "%s %s: the where bounds no target column (an exists bounds nothing)" verb st.tname;
      false

let rec statement q (s : sstmt) stat : stmt * (string * nty) list =
  match s with
  | S_select { distinct = dat; ssrc; items = its; swhere; order; slimit } ->
      let distinct = dat <> None in
      let src, scope = source q [] ~guard:false ~write_src:false ssrc in
      let where = Option.map (pred q scope ~guard:false) swhere in
      let agg, items, row = items q scope its in
      (* no distinct and no limit beside an aggregate (q:agg-shape@stmt); one row always *)
      if agg then (
        Option.iter (fun at -> fail "shape" at "an aggregate select takes no distinct: it is one row already") dat;
        Option.iter (fun (_, at) -> fail "shape" at "an aggregate select takes no limit: it is one row already") slimit);
      let order =
        List.map
          (fun (d, r) ->
            let c = to_col (resolve q scope r) in
            if agg then fail "shape" r.rat "order-by beside an aggregate: group by is not supported";
            if distinct && not (List.exists (fun i -> match i.expr with E_col x -> x.alias = c.alias && x.cname = c.cname | _ -> false) items) then
              fail "shape" r.rat "order-by of a distinct select names a selected column only";
            (d, c))
          order
      in
      (Select { distinct; src; items; where; order; limit = Option.map limit_of slimit }, row)
  | S_count { ssrc; swhere } ->
      let src, scope = source q [] ~guard:false ~write_src:false ssrc in
      (Count { src; where = Option.map (pred q scope ~guard:false) swhere }, [ ("n", { family = Integer; base = "int"; nullable = false }) ])
  | S_insert { d; svalues; sreturning; rat_ } ->
      let t, st = target q "insert" d in
      let values = assigns q [] "insert" (t, st) d.al svalues in
      complete "insert" (t, st) stat values;
      let returning = Option.map (fun (n : sname) -> returning (t, st) d.al n (Option.value rat_ ~default:n.sat)) sreturning in
      (Insert { alias = d.al; target = t; values; returning }, [])
  | S_insert_select { d; svalues; ssrc; swhere } ->
      let t, st = target q "insert" d in
      let src, scope = source q [] ~guard:false ~write_src:true ssrc in
      let values = assigns q scope "insert" (t, st) d.al svalues in
      complete "insert" (t, st) stat values;
      (Insert_select { alias = d.al; target = t; values; src; where = Option.map (pred q scope ~guard:false) swhere }, [])
  | S_update { d; sset; swhere } ->
      let t, st = target q "update" d in
      let scope = [ (d.al, (t, st, false)) ] in
      let set = assigns q scope "update" (t, st) d.al sset in
      let where = Option.map (pred q scope ~guard:false) swhere in
      if where <> None && is_login q st then login_write q d st;
      let own_row = write_where q "update" st d.al stat where in
      (Update { alias = d.al; target = t; set; where; own_row }, [])
  | S_delete { d; swhere } ->
      let t, st = target q "delete" d in
      let where = Option.map (pred q [ (d.al, (t, st, false)) ] ~guard:false) swhere in
      if where <> None && is_login q st then login_write q d st;
      let own_row = write_where q "delete" st d.al stat where in
      (Delete { alias = d.al; target = t; where; own_row }, [])
  | S_steps { sguard; ssteps } ->
      let guard = Option.map (pred q [] ~guard:true) sguard in
      let written = ref [] and changed = ref [] in
      let steps =
        List.mapi
          (fun i (name, st, at) ->
            q.reads <- [];
            let x, _ = statement q st at in
            (match List.find_opt (fun (t, _) -> List.mem t q.reads) (List.rev !written) with
             | Some (t, j) -> fails "shape" at "step %d reads %s, written by step %d: a later step reads only through (new N)" (i + 1) t j
             | None -> ());
            let tgt = match x with Insert { target; _ } | Insert_select { target; _ } | Update { target; _ } | Delete { target; _ } -> target | Select _ | Count _ | Steps _ -> fail "shape" at "a step is an insert, update, delete or insert-select" in
            (* an insert's ref checks are printed in the batch's leading if, before every step; the text
               checker drops what it knows of a table's owners after an update or delete of it (an insert splits
               nothing), so such a check against a table an earlier step updates or deletes cannot prove *)
            (match x with
             | Insert { values; _ } ->
                 List.iter
                   (fun ((c : col), v, fk) ->
                     match fk, v with
                     | Some (_, (parent : table)), (Param _ | Text _) -> (
                         match List.find_opt (fun (t, _) -> t = lc parent.tname) (List.rev !changed) with
                         | Some (t, j) ->
                             fails "write" at "step %d checks %s against %s, written by step %d: the batch checks an insert before its steps; use two queries" (i + 1) c.cname t j
                         | None -> ())
                     | _ -> ())
                   values
             | Insert_select _ | Update _ | Delete _ | Select _ | Count _ | Steps _ -> ());
            (match x with Update _ | Delete _ -> changed := (lc tgt.tname, i + 1) :: !changed | Insert _ | Insert_select _ | Select _ | Count _ | Steps _ -> ());
            written := (lc tgt.tname, i + 1) :: !written;
            (match name, x with
             | Some (n, nat), Insert { returning = Some r; target; _ } ->
                 if String.length (mapped n) >= max_name then fails "shape" nat "(as %s.. ..): the local @%s.. is longer than 128 characters" (String.sub n 0 16) (String.sub (mapped n) 0 16);
                 if List.exists (fun (_, (m, _, _)) -> lc m = lc (mapped n)) q.news then fails "duplicate" nat "step %s is defined twice" n;
                 (let m = lc (mapped n) in
                  if List.mem m q.env.reserved || builder_name m then
                    fails "shape" nat "(as %s ..): @%s is reserved" n (mapped n));
                 q.news <- (n, (mapped n, target, Some r.cname)) :: q.news
             | Some (n, nat), _ -> fails "shape" nat "(as %s ..) needs (returning \"column\") on its insert" n
             | None, _ -> ());
            (Option.map (fun (n, _) -> mapped n) name, x))
          ssteps
      in
      (Steps { guard; steps }, [])

and returning (t, (st : S.table)) alias (n : sname) at =
  match List.find_opt (fun (c : S.column) -> c.cname = n.s) st.columns with
  | Some c when c.identity -> to_col { r_alias = alias; r_table = t; r_st = st; r_col = c; fam = family_of (base_of c.ctype); base = base_of c.ctype; left = false; at_ = n.sat }
  | Some c -> fails "shape" at "%s.%s is not an identity column: (returning ..) names the identity" st.tname c.cname
  | None -> fails "shape" n.sat "%s has no column %s (names are exact)" st.tname n.s

(* the parameters of one query: one type each, mapped names distinct and unreserved; a row field may
   share a param's name (the row type is in its own module Row) *)
let finish_params q sq_at =
  let kn p = String.length p > 1 && p.[0] = 'k' && String.for_all (function '0' .. '9' -> true | _ -> false) (String.sub p 1 (String.length p - 1)) in
  let steps = List.map (fun (_, (m, _, _)) -> lc m) q.news in
  let ps =
    List.map
      (fun n ->
        match Hashtbl.find_opt q.params n with
        | None -> fails "shape" sq_at "(param %s): lost" n
        | Some p ->
        match p.pty with
        | None -> fails "type" p.pat "(param %s) meets no column: compare it with a column or assign it to one" n
        | Some (family, base, _) -> (n, p, { family; base; nullable = p.pnull && not p.pnn }))
      (List.rev q.porder)
  in
  ignore
    (List.fold_left
       (fun seen (n, p, _) ->
         let m = mapped n in
         if String.length m >= max_name then fails "shape" p.pat "(param %s..): @%s.. is longer than 128 characters" (String.sub n 0 16) (String.sub m 0 16);
         if List.mem (lc m) q.env.reserved || kn (lc m) || builder_name (lc m) || List.mem (lc m) steps then fails "shape" p.pat "(param %s): @%s is reserved" n m;
         if prefixed n then fails "shape" p.pat "(param %s): the prefixes l-, s-, m- belong to the generated records" n;
         if not (nl_field n) then fails "shape" p.pat "%s" (not_a_field (Printf.sprintf "(param %s)" n) n);
         (match List.assoc_opt (lc m) seen with
          | Some other -> fails "shape" p.pat "(param %s): (param %s) and (param %s) both map to @%s" n other n m
          | None -> ());
         (lc m, n) :: seen)
       [] ps);
  List.map (fun (n, _, t) -> (n, mapped n, t)) ps

(* the tables a statement writes *)
let rec written_tables = function
  | Insert { target; _ } | Insert_select { target; _ } | Update { target; _ } | Delete { target; _ } -> [ target.tname ]
  | Steps { steps; _ } -> List.concat_map (fun (_, x) -> written_tables x) steps
  | Select _ | Count _ -> []

(* a write to a table whose snapshot lists a trigger is what the text checker refuses for a hand text
   ([tb.triggers <> []], sql/policy-unparsed): the trigger's body is not checked. Refused at the (query ..) form,
   with no z3; with hints for a built query (it has no val to escape) *)
let trigger_write env (sq : squery) stmt =
  List.iter
    (fun t ->
      match S.find_table env.sc t with
      | Some tb when tb.triggers <> [] ->
          let span, path = sq.qat in
          let hint title = { Diag.title; applicability = Hint; kind = None; cls = Local; edits = [] } in
          raise
            (Refuse
               (Diag.make ~code:"sql/policy-unparsed" ~span ~path
                  ~fixes:
                    [ hint "write the statement as a hand text whose val carries (sql-unchecked access \"reason\")";
                      hint "remove the trigger from the schema snapshot only if the live schema has none" ]
                  (Printf.sprintf "sql-queries query %s: a write to `%s`: its trigger `%s` is not checked: unproved" sq.qname tb.tname (List.hd tb.triggers))))
      | _ -> ())
    (List.sort_uniq compare (written_tables stmt))

let check_query env (sq : squery) =
  let q = { env; aliases = Hashtbl.create 8; params = Hashtbl.create 8; porder = []; reads = []; news = [] } in
  let stmt, row = statement q sq.st sq.stat in
  trigger_write env sq stmt;
  let params = finish_params q sq.qat in
  { q_side = env.side; q_name = sq.qname; q_at = sq.qat; q_stmt = stmt; q_params = params; q_row = row; q_allows = sq.qallows }

let validate (l : loaded) f =
  match form_env l.l_pol l.l_sc f with
  | exception Refuse d -> Error (f.perrs @ [ d ])
  | exception e -> Error (f.perrs @ [ ice f.pat "form" e ])
  | env -> (
      let rs = List.map (fun q -> try Ok (check_query env q) with Refuse d -> Error d | e -> Error (ice q.qat ("query " ^ q.qname) e)) f.queries in
      match f.perrs @ List.filter_map (function Error d -> Some d | Ok _ -> None) rs with
      | [] -> Ok (List.filter_map Result.to_option rs)
      | ds -> Error (Diag.sort ds))

let name c = c.q_name
let module_name c = String.capitalize_ascii c.q_name
let span c = c.q_at
let stmt c = c.q_stmt
let params c = c.q_params
let principal c = c.q_side
let row c = c.q_row
let lint_allows c = c.q_allows

let heads =
  [ ("sql-queries", "(sql-queries Import.policy (principal Who)? (query NAME ..)+)  built SQL queries, scoped to the principal by construction");
    ("query", "(query NAME (lint-allow LINT \"reason\")* statement)  sql-queries: one query, module Name");
    ("select", "(select (distinct)? (from A \"t\") join* (columns item+) (where pred)? (order-by ord+)? (limit N)?)  sql-queries: rows");
    ("count", "(count (from A \"t\") join* (where pred)?)  sql-queries: one row, n : int");
    ("insert", "(insert A \"t\" (values (\"col\" value)+) (returning \"identity\")?)  sql-queries: the owner column is filled");
    ("update", "(update A \"t\" (set (\"col\" value)+) (where pred)?)  sql-queries: no where: the login table's own row");
    ("delete", "(delete A \"t\" (where pred)?)  sql-queries: no where: the login table's own row");
    ("steps", "(steps (guard pred)? step+)  sql-queries: one batch of writes, insert update delete insert-select (as N insert)");
    ("insert-select", "(insert-select A \"t\" ((\"col\" value)+) (from A \"t\") join* (where pred)?)  sql-queries: a step");
    ("as", "(as N (insert .. (returning \"identity\")))  sql-queries: a step whose new id is (new N); (as NAME expr) names an item");
    ("guard", "(guard pred)  sql-queries steps: the batch runs only when it holds; if_safe forms only");
    ("from", "(from A \"table\")  sql-queries: the first source, alias A");
    ("join", "(join A \"table\" (on (col A \"c\") (col B \"c\")))  sql-queries: along a one-column foreign key");
    ("left-join", "(left-join A \"table\" (on (col A \"c\") (col B \"c\")))  sql-queries: as join, null-extended");
    ("columns", "(columns item+)  sql-queries select: (col A \"c\") or (as NAME (col ..)|N|(max (col ..))|(min (col ..)))");
    ("where", "(where pred)  sql-queries: = <> < <= > >= is-null not-null in and or not exists");
    ("order-by", "(order-by (asc (col A \"c\"))|(desc (col A \"c\"))+)  sql-queries select");
    ("limit", "(limit N)  sql-queries select: at most N rows, 1 .. 2147483647");
    ("exists", "(exists (from A \"t\") join* (where pred)?)  sql-queries: a correlated subquery, scoped");
    ("col", "(col A \"column\")  sql-queries: a column of alias A, named exactly as the snapshot");
    ("param", "(param name)  sql-queries: a field of the query's params record, @name with - as _");
    ("text", "(text \"constant\")  sql-queries: a printable ASCII constant, sent as a parameter");
    ("now", "(now)  sql-queries: the current UTC time, for a date/time column");
    ("new", "(new N)  sql-queries steps: the id the (as N ..) insert created");
    ("login-id", "(login-id)  sql-queries: the signed-in principal's key (Staff-as: the target)");
    ("max", "(max (col A \"c\"))  sql-queries item: never beside a plain column");
    ("min", "(min (col A \"c\"))  sql-queries item: never beside a plain column") ]
