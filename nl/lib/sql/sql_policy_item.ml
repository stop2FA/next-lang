(* the policy item's reader. Every refusal is sql/policy-shape at the
   offending form; a reason ([global-read]) is read by Core_parse.reason (required, one line, at most 120 B,
   parse/bad-form). *)

type lit = Int of int | Str of string
type term = Param of string | Lit of lit

type pred =
  | And of pred list
  | Or of pred list
  | Not of pred
  | Cmp of string * term * term
  | Is_null of term
  | Owns of string * term
  | Principal of term
  | Staff

type clause_node =
  | Dialect
  | Schema of string
  | Login of { table : string; principal : string; matches : (string * string) list; requires : (string * lit) list }
  | Staff_clause of { matches : (string * string) list; param : string; ty : string }
  | Principal_param of { param : string; ty : string }
  | Tenant of string * string
  | Owned of string * (string * string) list
  | Same_tenant of string
  | Link of string
  | Reads of [ `Checked | `Unchecked ]
  | Global_read of { table : string; columns : string list; reason : string }
  (* a snapshot table no principal owns, counted *)
  | Global of { table : string; reason : string }
  (* an FK column whose written value must be NULL or the key of a TARGET row the principal owns *)
  | Ref of { table : string; column : string; target : string }
  (* a procedure contract; [body] None is a trusted declaration (counted in trust.sql_unchecked) *)
  | Procedure of proc
  | Writes of { query : string; sets : (string * string list) list }
  | Writes_declared_all

and proc = {
  pname : string;
  body : string option;
  params : string list option;  (* the formals in order, "@name"; None: the body's *)
  outputs : string list;  (* the formals the procedure may assign through an output argument *)
  preads : string list;
  pwrites : string list;
  requires : pred option;
}

type clause = { c : clause_node; cspan : Loc.span; cpath : int list }
type t = { name : string; schema : string; clauses : clause list; span : Loc.span; path : int list }

exception Shape of Diag.t

let clip n s = if String.length s <= n then s else String.sub s 0 (n - 3) ^ "..."

let shape (s : Sexp.t) msg =
  raise
    (Shape
       (Diag.make ~code:"sql/policy-shape" ~span:s.span ~path:s.path
          ~fixes:[ { Diag.title = "write the clause as the vocabulary page shows it"; applicability = Hint; kind = None; cls = Local; edits = [] } ]
          (clip 160 msg)))

let head (s : Sexp.t) = match s.node with List (Paren, { node = Atom (Ident, h); _ } :: _) -> Some h | _ -> None
let is_policy s = head s = Some "sql-policy"

let str ctx (s : Sexp.t) =
  match s.node with
  | Atom (String, l) -> ( match Sexp.string_value l with Some v when String.trim v <> "" -> v | _ -> shape s (ctx ^ ": an empty name"))
  | _ -> shape s (Printf.sprintf "%s: expected a string literal" ctx)

(* an SQL name: compared lowercased, as T-SQL's default collation and Sql_parse do *)
let name ctx s = String.lowercase_ascii (str ctx s)

let param ctx s =
  let v = name ctx s in
  if String.length v < 2 || v.[0] <> '@' || v.[1] = '@' then shape s (Printf.sprintf "%s: a placeholder is \"@name\"" ctx) else v

let lit ctx (s : Sexp.t) =
  match s.node with
  | Atom (Int, n) -> ( match int_of_string_opt n with Some i -> Int i | None -> shape s (ctx ^ ": an integer out of range"))
  | Atom (String, l) -> Str (Option.value (Sexp.string_value l) ~default:l)
  | _ -> shape s (ctx ^ ": expected an integer or string literal")

let term ctx (s : Sexp.t) =
  match lit ctx s with Str v when String.length v > 1 && v.[0] = '@' -> Param (param ctx s) | l -> Lit l

let ty_name ctx (s : Sexp.t) =
  match s.node with
  | Atom (Ident, n) -> n
  | _ -> shape s (ctx ^ ": expected a type name such as Staff.email")

let args (s : Sexp.t) = match s.node with List (Paren, _ :: a) -> a | _ -> []

let rec pred (s : Sexp.t) =
  let a = args s in
  match head s, a with
  | Some "and", (_ :: _ as l) -> And (List.map pred l)
  | Some "or", (_ :: _ as l) -> Or (List.map pred l)
  | Some "not", [ p ] -> Not (pred p)
  | Some (("=" | "<>" | "<" | "<=" | ">" | ">=") as o), [ x; y ] -> Cmp (o, term "requires" x, term "requires" y)
  | Some "is-null", [ x ] -> Is_null (term "requires" x)
  | Some "owns", [ t; x ] -> Owns (name "owns" t, term "owns" x)
  | Some "principal?", [ x ] -> Principal (term "principal?" x)
  | Some "staff", [] -> Staff
  | _ -> shape s "a policy predicate is and, or, not, = <> < <= > >=, is-null, owns, principal? or staff"

let matches ctx l =
  List.map
    (fun (m : Sexp.t) ->
      match head m, args m with
      | Some "match", [ c; p ] -> (name ctx c, param ctx p)
      | _ -> shape m (ctx ^ ": expected (match \"COLUMN\" \"@param\")"))
    l

let unsupported (s : Sexp.t) h = shape s (Printf.sprintf "`%s` is not supported" h)

let clause (s : Sexp.t) : clause_node =
  let a = args s in
  let split_while h l = List.partition (fun x -> head x = Some h) l in
  match head s, a with
  | Some "dialect", [ { node = Atom (Ident, "mssql"); _ } ] -> Dialect
  | Some "dialect", [ { node = Atom (Ident, "pg"); _ } ] -> shape s "`(dialect pg)` is not supported"
  | Some "schema", [ f ] -> Schema (str "schema" f)
  | Some "login", t :: pc :: (_ :: _ as rest) ->
      let ms, rs = split_while "match" rest in
      let requires =
        List.map
          (fun (r : Sexp.t) ->
            match head r, args r with
            | Some "require", [ c; v ] -> (name "require" c, lit "require" v)
            | _ -> shape r "login: after the matches only (require \"COLUMN\" LITERAL)")
          rs
      in
      if ms = [] then shape s "login: at least one (match \"COLUMN\" \"@param\")";
      Login { table = name "login" t; principal = name "login" pc; matches = matches "login" ms; requires }
  | Some "staff", (_ :: _ as rest) -> (
      match List.rev rest with
      | ({ node = List (Paren, [ { node = Atom (Ident, "param"); _ }; p; ty ]); _ }) :: (_ :: _ as ms) ->
          Staff_clause { matches = matches "staff" (List.rev ms); param = param "staff" p; ty = ty_name "staff" ty }
      | _ -> shape s "staff: (staff (match \"COLUMN\" \"@param\")+ (param \"@param\" TYPE))")
  | Some "principal", [ p; ty ] -> Principal_param { param = param "principal" p; ty = ty_name "principal" ty }
  | Some "tenant", [ t; c ] -> Tenant (name "tenant" t, name "tenant" c)
  | Some "owned", t :: (_ :: _ as vias) ->
      Owned
        ( name "owned" t,
          List.map
            (fun (v : Sexp.t) ->
              match head v, args v with
              | Some "via", [ c; r ] -> (name "via" c, name "via" r)
              | _ -> shape v "owned: expected (via \"FK-COLUMN\" \"TABLE\")")
            vias )
  | Some "same-tenant", [ t ] -> Same_tenant (name "same-tenant" t)
  | Some "link", [ t ] -> Link (name "link" t)
  | Some "reads", [ { node = Atom (Ident, "checked"); _ } ] -> Reads `Checked
  | Some "reads", [ { node = Atom (Ident, "unchecked"); _ } ] -> Reads `Unchecked
  | Some "global-read", [ t; ({ node = List (Paren, (_ :: _ as cols)); _ }); r ] ->
      Global_read
        { table = name "global-read" t; columns = List.map (name "global-read") cols;
          reason = Core_parse.reason "global-read" "(global-read \"TABLE\" (\"COLUMN\"+) \"reason\")" r }
  | Some "global", [ t; r ] -> Global { table = name "global" t; reason = Core_parse.reason "global" "(global \"TABLE\" \"reason\")" r }
  | Some "ref", [ t; c; rt ] -> Ref { table = name "ref" t; column = name "ref" c; target = name "ref" rt }
  | Some "procedure", n :: rest ->
      let usage = "procedure: (procedure \"NAME\" [(body \"FILE\")] [(params \"@p\"*)] [(outputs \"@p\"*)] [(reads \"T\"*)] [(writes \"T\"*)] [(requires PRED)])" in
      let seen = ref [] in
      let pname =
        (* `dbo.p` is `p`; another schema is outside the model (unqualified names are dbo) *)
        let s = name "procedure" n in
        let s = if String.length s > 4 && String.sub s 0 4 = "dbo." then String.sub s 4 (String.length s - 4) else s in
        if String.contains s '.' then shape n (Printf.sprintf "procedure %s: a name in a schema other than dbo is outside the model" (clip 40 s));
        s
      in
      let p = ref { pname; body = None; params = None; outputs = []; preads = []; pwrites = []; requires = None } in
      List.iter
        (fun (x : Sexp.t) ->
          let h = match head x with Some h -> h | None -> shape x usage in
          if List.mem h !seen then shape x (Printf.sprintf "procedure: `%s` twice" h);
          seen := h :: !seen;
          let a = args x in
          match h, a with
          | "body", [ f ] -> p := { !p with body = Some (str "body" f) }
          | "params", l -> p := { !p with params = Some (List.map (param "params") l) }
          | "outputs", l -> p := { !p with outputs = List.map (param "outputs") l }
          | "reads", l -> p := { !p with preads = List.map (name "reads") l }
          | "writes", l -> p := { !p with pwrites = List.map (name "writes") l }
          | "requires", [ q ] -> p := { !p with requires = Some (pred q) }
          | _ -> shape x usage)
        rest;
      if !p.pname = "sp_executesql" then shape n "procedure: sp_executesql runs dynamic SQL and takes no contract, and (sql-unchecked access ..) does not admit it";
      (match !p.params with
       | Some ps -> List.iter (fun o -> if not (List.mem o ps) then shape s (Printf.sprintf "procedure %s: output %s is no param" !p.pname o)) !p.outputs
       | None -> ());
      Procedure !p
  | Some "writes", { node = Atom (Ident, q); _ } :: (_ :: _ as sets) ->
      Writes
        { query = q;
          sets =
            List.map
              (fun (x : Sexp.t) ->
                match x.node with
                | List (Paren, t :: (_ :: _ as cols)) -> (name "writes" t, List.map (name "writes") cols)
                | _ -> shape x "writes: expected (\"TABLE\" \"COLUMN\"+)")
              sets }
  | Some "writes-declared", [ { node = Atom (Ident, "all"); _ } ] -> Writes_declared_all
  | Some ("transitions" | "invariant" as h), _ -> unsupported s h
  | Some h, _ when List.mem h [ "dialect"; "schema"; "login"; "staff"; "principal"; "tenant"; "owned"; "same-tenant"; "link"; "reads"; "global-read"; "global"; "ref"; "procedure"; "writes"; "writes-declared" ] ->
      shape s (Printf.sprintf "`%s`: malformed; see the vocabulary page" h)
  | Some h, _ -> shape s (Printf.sprintf "`%s` is no sql-policy clause" (clip 40 h))
  | None, _ -> shape s "a clause is a parenthesised form headed by its name"

let repeatable = [ "tenant"; "owned"; "same-tenant"; "link"; "global-read"; "global"; "ref"; "procedure"; "writes" ]

let parse (s : Sexp.t) : (t, Diag.t) result =
  try
    match s.node with
    | List (Paren, _ :: { node = Atom (Ident, n); _ } :: (_ :: _ as cls)) ->
        let read (x : Sexp.t) = { c = clause x; cspan = x.span; cpath = x.path } in
        let cls = List.map (fun x -> (x, read x)) cls in
        (match cls with
        | (_, { c = Dialect; _ }) :: (_, { c = Schema _; _ }) :: _ -> ()
        | (_, { c = Dialect; _ }) :: (x, _) :: _ -> shape x "the second clause is (schema \"FILE\")"
        | (_, { c = Dialect; _ }) :: [] -> shape s "(schema \"FILE\") follows (dialect mssql)"
        | (x, _) :: _ -> shape x "the first clause is (dialect mssql)"
        | [] -> ());
        let seen = Hashtbl.create 8 in
        List.iter
          (fun (x, _) ->
            match head x with
            | Some h when (not (List.mem h repeatable)) && Hashtbl.mem seen h -> shape x (Printf.sprintf "`%s` at most once per policy" h)
            | Some h -> Hashtbl.replace seen h ()
            | None -> ())
          cls;
        let tables c = match c with Tenant (t, _) | Owned (t, _) | Global { table = t; _ } -> [ t ] | _ -> [] in
        let all = List.concat_map (fun (_, c) -> tables c.c) cls in
        List.iter
          (fun (x, c) ->
            match c.c with
            | (Tenant (t, _) | Owned (t, _) | Global { table = t; _ }) when List.length (List.filter (( = ) t) all) > 1 ->
                shape x (Printf.sprintf "`%s` has more than one tenant, owned or global clause" t)
            | Ref { table; column; _ } when List.length (List.filter (fun (_, (c : clause)) -> match c.c with Ref r -> r.table = table && r.column = column | _ -> false) cls) > 1 ->
                shape x (Printf.sprintf "`ref %s %s` twice" table column)
            | _ -> ())
          cls;
        let schema = List.find_map (fun (_, c) -> match c.c with Schema f -> Some f | _ -> None) cls in
        Ok { name = n; schema = Option.get schema; clauses = List.map snd cls; span = s.span; path = s.path }
    | _ -> shape s "(sql-policy NAME (dialect mssql) (schema \"FILE\") clause+)"
  with
  | Shape d -> Error d
  | Core_parse.Fail d -> Error d

let type_names p =
  List.filter_map (fun c -> match c.c with Staff_clause { ty; _ } | Principal_param { ty; _ } -> Some (ty, c) | _ -> None) p.clauses

let heads =
  [ ("sql-policy", "(sql-policy NAME (dialect mssql) (schema \"snapshot.json\") clause+)  a .nli item: SQL access policy, emits nothing");
    ("login", "(login \"TABLE\" \"PRINCIPAL-COL\" (match \"COL\" \"@param\")+ (require \"COL\" LITERAL)*)  sql-policy: who signs in");
    ("staff", "(staff (match \"COL\" \"@param\")+ (param \"@param\" TYPE))  sql-policy: a login that may touch every owner");
    ("principal", "(principal \"@param\" TYPE)  sql-policy: a parameter whose value is a principal");
    ("tenant", "(tenant \"TABLE\" \"OWNER-COL\")  sql-policy: a table owned by a principal column");
    ("owned", "(owned \"TABLE\" (via \"FK-COL\" \"TABLE\")+)  sql-policy: owner through foreign keys");
    ("same-tenant", "(same-tenant \"TABLE\")  sql-policy: every via owner equal");
    ("link", "(link \"TABLE\")  sql-policy: an owned link table, a delete needs any one via, counted");
    ("reads", "(reads checked)  sql-policy: reads checked (default) or unchecked");
    ("global-read", "(global-read \"TABLE\" (\"COL\"+) \"reason\")  sql-policy: columns any principal may read, counted");
    ("global", "(global \"TABLE\" \"reason\")  sql-policy: a table no principal owns, counted");
    ("ref", "(ref \"TABLE\" \"FK-COL\" \"TARGET\")  sql-policy: a written FK value is NULL or the key of an owned TARGET row");
    ("procedure", "(procedure \"NAME\" (body \"FILE.sql\") (params ..) (outputs ..) (reads ..) (writes ..) (requires PRED))  sql-policy: a procedure contract");
    ("writes", "(writes QUERY-VAL (\"TABLE\" \"COL\"+)+)  sql-policy: a query's declared write set");
    ("writes-declared", "(writes-declared all)  sql-policy: every write query declares its write set");
    ("sql-unchecked", "(val q : T (sql-unchecked access \"reason\") (Mssql.read-query ..))  a query val outside the policy, counted") ]

(* one policy per dialect (every policy is mssql); reported at the second and later ones *)
let duplicates = function
  | [] | [ _ ] -> []
  | first :: rest ->
      List.map
        (fun p ->
          Diag.make ~code:"sql/policy-duplicate" ~span:p.span ~path:p.path
            ~fixes:[ { Diag.title = "keep one policy per dialect"; applicability = Hint; kind = None; cls = Local; edits = [] } ]
            (clip 160 (Printf.sprintf "two mssql policies: %s, %s" first.name p.name)))
        rest

(* fail closed: the (schema FILE) snapshot is read and every table, column and FK the policy names is
   resolved against it at check time; a missing, unreadable or malformed snapshot is sql/policy-shape at the policy *)
let lc = String.lowercase_ascii

let match_cols p =
  let login = List.find_map (fun c -> match c.c with Login { table; matches; _ } -> Some (lc table, matches) | _ -> None) p.clauses in
  let staff = List.concat_map (fun c -> match c.c with Staff_clause { matches; _ } -> matches | _ -> []) p.clauses in
  Option.map (fun (t, ms) -> (t, List.sort_uniq compare (List.map (fun (c, _) -> lc c) (ms @ staff)))) login

let at_policy p msg =
  Diag.make ~code:"sql/policy-shape" ~span:p.span ~path:p.path
    ~fixes:[ { Diag.title = "regenerate the snapshot with nl-sql schema, or fix the (schema ..) path"; applicability = Hint; kind = None; cls = Local; edits = [] } ]
    (clip 160 msg)

(* through Source, so nl serve's trace holds the snapshot and a changed snapshot re-checks *)
let load p =
  match Source.read p.schema with
  | exception Sys_error _ -> Error (at_policy p (Printf.sprintf "policy %s: no schema snapshot %s" p.name (Filename.basename p.schema)))
  | s -> (
      match Sql_schema.of_string s with
      | Ok t -> Ok t
      | Error m -> Error (at_policy p (Printf.sprintf "policy %s: %s: %s" p.name (Filename.basename p.schema) m)))

let validate p (sc : Sql_schema.t) =
  let bad (c : clause) msg =
    Diag.make ~code:"sql/policy-shape" ~span:c.cspan ~path:c.cpath
      ~fixes:[ { Diag.title = "name a table and column of the schema snapshot"; applicability = Hint; kind = None; cls = Local; edits = [] } ]
      (clip 160 msg)
  in
  let file = Filename.basename p.schema in
  let table c t k = match Sql_schema.find_table sc t with Some tb -> k tb | None -> [ bad c (Printf.sprintf "`%s` is no table of %s" t file) ] in
  let col c tb n = match Sql_schema.column tb n with Some _ -> [] | None -> [ bad c (Printf.sprintf "`%s.%s` is no column of %s" tb.Sql_schema.tname n file) ] in
  let cols c t l = table c t (fun tb -> List.concat_map (col c tb) l) in
  List.concat_map
    (fun (c : clause) ->
      match c.c with
      | Login { table = t; principal; matches; requires } -> (
          match cols c t ((principal :: List.map fst matches) @ List.map fst requires) with
          | _ :: _ as l -> l
          | [] -> (
              match Option.bind (Sql_schema.find_table sc t) (fun tb -> Sql_schema.column tb principal) with
              | Some cl when not (List.mem (lc (List.hd (String.split_on_char '(' cl.Sql_schema.ctype))) [ "int"; "bigint"; "smallint"; "tinyint" ]) ->
                  [ bad c (Printf.sprintf "`login %s`: the principal column %s is %s, not an integer type" t principal cl.Sql_schema.ctype) ]
              | Some _ | None -> []))
      | Staff_clause { matches; param; _ } -> (
          (* the typed param is the one every match compares, so the staff identity is of TYPE *)
          let key s = lc (if String.length s > 0 && s.[0] = '@' then String.sub s 1 (String.length s - 1) else s) in
          let untyped = List.filter (fun (_, m) -> key m <> key param) matches in
          (if untyped <> [] then
             [ bad c
                 (Printf.sprintf "staff: the match param `%s` (column %s) is not the typed param `%s`; every staff match compares the typed param" (snd (List.hd untyped)) (fst (List.hd untyped)) param) ]
           else [])
          @
          match List.find_map (fun (x : clause) -> match x.c with Login { table; _ } -> Some table | _ -> None) p.clauses with
          | Some t -> cols c t (List.map fst matches)
          | None -> [ bad c "staff: the policy has no login clause" ])
      | Tenant (t, col_) -> (
          (* an owner is an integer (the model compares owners and principals as Int) *)
          match cols c t [ col_ ] with
          | _ :: _ as l -> l
          | [] -> (
              match Option.bind (Sql_schema.find_table sc t) (fun tb -> Sql_schema.column tb col_) with
              | Some cl when not (List.mem (lc (List.hd (String.split_on_char '(' cl.Sql_schema.ctype))) [ "int"; "bigint"; "smallint"; "tinyint" ]) ->
                  [ bad c (Printf.sprintf "`tenant %s %s`: the owner column is %s, not an integer type" t col_ cl.Sql_schema.ctype) ]
              | Some _ | None -> []))
      | Same_tenant t -> table c t (fun _ -> [])
      | Link t ->
          let vias = List.concat_map (fun (x : clause) -> match x.c with Owned (t', l) when lc t' = lc t -> l | _ -> []) p.clauses in
          if List.length vias < 2 then [ bad c (Printf.sprintf "`link %s`: no (owned \"%s\" ..) clause with two vias or more" t t) ] else []
      | Global_read { table = t; columns; _ } -> cols c t columns
      | Writes { sets; _ } -> List.concat_map (fun (t, l) -> cols c t l) sets
      | Owned (t, vias) ->
          table c t (fun tb ->
              List.concat_map
                (fun (fk, rt) ->
                  let is_fk (x : Sql_schema.fk) = List.map lc x.fcols = [ lc fk ] && lc x.ftable = lc rt in
                  if not (List.exists is_fk tb.fks) then [ bad c (Printf.sprintf "`owned %s`: `%s` is no FK to `%s` in %s" t fk rt file) ]
                  else
                    match Sql_schema.find_table sc rt with
                    | Some rtb when List.exists (fun (k : Sql_schema.key) -> k.kind = Pk) rtb.keys -> []
                    | _ -> [ bad c (Printf.sprintf "`owned %s`: `%s` has no primary key in %s" t rt file) ])
                vias)
      | Procedure pr ->
          (* every table a contract names is in the snapshot; an owns table is a tenant table with a 1-column PK *)
          let rec owns acc = function
            | And l | Or l -> List.fold_left owns acc l
            | Not q -> owns acc q
            | Owns (t, _) -> t :: acc
            | Cmp _ | Is_null _ | Principal _ | Staff -> acc
          in
          List.concat_map (fun t -> table c t (fun _ -> [])) (pr.preads @ pr.pwrites)
          @ List.concat_map
              (fun t ->
                table c t (fun tb ->
                    let tenant = List.exists (fun (x : clause) -> match x.c with Tenant (t', _) -> lc t' = lc t | _ -> false) p.clauses in
                    match List.filter (fun (k : Sql_schema.key) -> k.kind = Pk) tb.keys with
                    | [ { kcols = [ _ ]; _ } ] when tenant -> []
                    | _ -> [ bad c (Printf.sprintf "procedure %s: `owns %s` needs a tenant table with a one-column primary key" pr.pname t) ]))
              (owns [] (Option.value pr.requires ~default:(And [])))
      | Global { table = t; _ } -> table c t (fun _ -> [])
      | Ref { table = t; column; target } ->
          (* an FK of the snapshot from TABLE.COLUMN to TARGET's one-column primary key; TARGET a tenant table *)
          table c t (fun tb ->
              let is_tenant = List.exists (fun (x : clause) -> match x.c with Tenant (t', _) -> lc t' = lc target | _ -> false) p.clauses in
              match Sql_schema.find_table sc target with
              | None -> [ bad c (Printf.sprintf "`%s` is no table of %s" target file) ]
              | Some rtb -> (
                  match List.filter (fun (k : Sql_schema.key) -> k.kind = Pk) rtb.keys with
                  | [ { kcols = [ pk ]; _ } ] when is_tenant ->
                      let is_fk (x : Sql_schema.fk) = List.map lc x.fcols = [ lc column ] && lc x.ftable = lc target && List.map lc x.frefcols = [ lc pk ] in
                      if List.exists is_fk tb.fks then [] else [ bad c (Printf.sprintf "`ref %s %s`: no FK to the primary key of `%s` in %s" t column target file) ]
                  | _ -> [ bad c (Printf.sprintf "`ref %s %s %s`: the target is no tenant table with a one-column primary key" t column target) ]))
      | Dialect | Schema _ | Principal_param _ | Reads _ | Writes_declared_all -> [])
    p.clauses

(* the snapshot's FK columns into a tenant table that no clause checks (not the table's tenant owner
   column, not an owned via, no (ref ..)): [nl audit --sql] lists them and trust.sql_unchecked counts them *)
let unchecked_refs p (sc : Sql_schema.t) =
  let tenant t = List.exists (fun c -> match c.c with Tenant (t', _) -> lc t' = lc t | _ -> false) p.clauses in
  let checked t col =
    List.exists
      (fun c ->
        match c.c with
        | Tenant (t', oc) -> lc t' = lc t && lc oc = lc col
        | Owned (t', vias) -> lc t' = lc t && List.exists (fun (v, _) -> lc v = lc col) vias
        | Ref r -> lc r.table = lc t && lc r.column = lc col
        | _ -> false)
      p.clauses
  in
  List.concat_map
    (fun (tb : Sql_schema.table) ->
      List.filter_map
        (fun (fk : Sql_schema.fk) ->
          let cols = String.concat "," (List.map lc fk.fcols) in
          if tenant fk.ftable && not (checked tb.tname cols) then Some (lc tb.tname, cols, lc fk.ftable) else None)
        tb.fks)
    sc.tables
