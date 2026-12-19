(* The SQL policy checks of 03 §4.10, access (kind 1) and the effect shape (kind 2). For access, a text
   is walked statement by statement (straight-line SSA); every value is a pair (null, value); every read,
   update, delete or insert on a policy table gives one obligation, decided by Solver.check in its own
   script (06 §9). A principal is the principal column of a row of the login table that the text knows
   exists and whose match and require columns hold (a membership row); staff is such a row whose staff
   matches also hold. *)

module P = Sql_parse
module I = Sql_policy_item
module Sc = Sql_schema

let lc = String.lowercase_ascii
let strip_at s = if String.length s > 0 && s.[0] = '@' then String.sub s 1 (String.length s - 1) else s

(* ---------- terms ---------- *)

type v = { n : string; x : string; sort : string }
(* n: the SMT Bool "is null"; x: the value term of sort [sort] *)

type b = { t : string; f : string }
(* a predicate: "is TRUE", "is FALSE"; UNKNOWN is neither *)

let tru = { t = "true"; f = "false" }
let conj l = match List.filter (( <> ) "true") l with [] -> "true" | [ x ] -> x | l -> "(and " ^ String.concat " " l ^ ")"
let disj l = match List.filter (( <> ) "false") l with [] -> "false" | [ x ] -> x | l -> "(or " ^ String.concat " " l ^ ")"
let neg x = if x = "true" then "false" else if x = "false" then "true" else "(not " ^ x ^ ")"
let imp a c = if a = "true" then c else "(=> " ^ a ^ " " ^ c ^ ")"
let ite c a b = if a = b then a else "(ite " ^ c ^ " " ^ a ^ " " ^ b ^ ")"
let band a b = { t = conj [ a.t; b.t ]; f = disj [ a.f; b.f ] }
let bor a b = { t = disj [ a.t; b.t ]; f = conj [ a.f; b.f ] }
let bnot a = { t = a.f; f = a.t }

(* integer-like types are Int, every other family one uninterpreted sort *)
let sort_of_type ty =
  match lc ty with
  | "int" | "bigint" | "bit" | "tinyint" | "smallint" -> "Int"
  | "varchar" | "nvarchar" | "char" | "nchar" | "text" | "ntext" | "sysname" | "string" -> "Str"
  | "varbinary" | "binary" | "image" -> "Bin"
  | "datetime" | "datetime2" | "smalldatetime" | "date" | "time" | "datetimeoffset" -> "Time"
  | "decimal" | "numeric" | "money" | "smallmoney" | "float" | "real" -> "Dec"
  | t when String.length t > 4 && String.sub t 0 4 = "dbo." -> "Tbl"
  | _ -> "Str"

(* ---------- the script under construction ---------- *)

type row = { rid : string; table : string; label : string; db : string; mutable cols : (string * v) list }
(* db: the row exists in the database (keys and FK owners hold of it); the existence literal of [rows] is the
   stronger "the text knows it, with its conditions" (a witness), which implies db *)

type env = {
  schema : Sc.t;
  policy : I.t;
  src : string;
  mutable decls : string list;  (* reversed *)
  mutable axioms : string list;  (* reversed; facts true of the database, whatever the path *)
  mutable names : (string * string) list;  (* SMT constant -> source label *)
  mutable rows : (row * string) list;  (* every row constant, with its existence literal *)
  mutable lits : (string * string) list;  (* string literal -> constant (identical literals one constant) *)
  mutable counter : int;
  mutable uninterp : bool;  (* an uninterpreted function occurred (may_be_spurious) *)
  mutable sorts : string list;
  mutable writes : string list;  (* reversed: each written table, "*" for a statement that may write any *)
  mutable epoch : (string * string list) list;  (* rid -> the writes before it was made (owners) *)
  mutable nowit : string list;  (* rids never a login witness: inserted and write-target rows *)
  mutable refused : (string * (int * int)) list;  (* reversed: why the batch is outside the allowlist *)
  mutable widths : (string * int) list;  (* an Int value term -> the rank of its integer type *)
  mutable called : string list;  (* the contracted procedures an exec of the text names *)
  mutable creads : string list;  (* the reads of the contracted procedures an exec names *)
  body_text : string -> string option;  (* a contract's (body FILE) text *)
  mutable tvars : (string * (string * string) list) list;  (* a declared table variable's columns *)
  ptys : (string * string) list option;
      (* each placeholder's declared SQL type (lowercase name -> base type), from the params' sqltype list or a
         body's formals; None: untyped (bare-text checks), the context gives a parameter its sort *)
  mutable tyof : (string * (bool * string * string)) list;  (* a value term -> (a parameter?, its label, its SQL type) *)
  pfull : (string * string) list;
      (* each placeholder's declared SQL type with its length, precision or scale ("nvarchar(max)",
         "decimal(19,2)"), lowercase name -> type; [] when untyped *)
  escape : bool;
      (* the text is a val's under (sql-unchecked access ..): walked for [live] only *)
  mutable live : (string * (int * int)) list;
      (* reversed: the refusals an access escape does not waive: a table or column outside the schema snapshot
         or a name whose object the snapshot cannot show, a text the walker cannot read as SQL Server does, a
         statement it does not walk, and (under the escape only) a login match column outside an equality *)
}

let line_of env pos =
  let n = ref 1 in
  String.iteri (fun i c -> if i < pos && c = '\n' then incr n) env.src;
  !n

let fresh env base =
  env.counter <- env.counter + 1;
  let clean = String.map (fun c -> match c with 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' -> c | _ -> '_') base in
  Printf.sprintf "%s_%d" clean env.counter

(* the integer types by width; a value of unknown type is taken as bigint *)
let int_rank ty = match lc ty with "bit" -> Some 0 | "tinyint" -> Some 1 | "smallint" -> Some 2 | "int" -> Some 3 | "bigint" -> Some 4 | _ -> None

let width env x =
  let lit = match int_of_string_opt x with Some n -> Some n | None -> (match Scanf.sscanf_opt x "(- %d)%!" (fun n -> -n) with Some n -> Some n | None -> None) in
  match lit with
  | Some n when n = 0 || n = 1 -> 0
  | Some n when n >= 0 && n <= 255 -> 1
  | Some n when n >= -32768 && n <= 32767 -> 2
  | Some n when n >= -2147483648 && n <= 2147483647 -> 3
  | Some _ -> 4
  | None -> Option.value (List.assoc_opt x env.widths) ~default:4

let note_width env x k = if not (List.mem_assoc x env.widths) then env.widths <- (x, k) :: env.widths

(* a value built of others (ite, coalesce, arithmetic) is as wide as its widest part *)
let join_width env x parts = note_width env x (List.fold_left (fun a p -> max a (width env p)) 0 parts)

let use_sort env s = if s <> "Int" && s <> "Bool" && not (List.mem s env.sorts) then env.sorts <- env.sorts @ [ s ]

let const env ?label base sort =
  let c = fresh env base in
  use_sort env sort;
  env.decls <- Printf.sprintf "(declare-const %s %s)" c sort :: env.decls;
  (match label with Some l -> env.names <- (c, l) :: env.names | None -> ());
  c

let axiom env a = if a <> "true" then env.axioms <- a :: env.axioms

(* a fresh nullable value; [nullable = false] makes it a bare value *)
let value env ?label ~nullable base sort =
  let x = const env ?label base sort in
  let n = if nullable then const env ?label:(Option.map (fun l -> l ^ " is null") label) (base ^ "_n") "Bool" else "false" in
  { n; x; sort }

(* an identical literal is one constant; distinct literals are NOT distinct: under a
   case-insensitive collation and trailing-space padding 'a' = 'A ' is TRUE, so their comparison is an unknown *)
let str_lit env s =
  match List.assoc_opt s env.lits with
  | Some c -> c
  | None ->
      let c = const env ~label:("'" ^ s ^ "'") "lit" "Str" in
      env.lits <- (s, c) :: env.lits;
      c

let refuse env span m = env.refused <- (m, span) :: env.refused

(* a refusal that stands under an access escape too; without one it is an ordinary refusal *)
let refuse_live env span m =
  refuse env span m;
  env.live <- (m, span) :: env.live

(* a NULL of [sort]: its value term is of that sort (a Str NULL written as the Int "0" would be a z3 sort
   error, an unproved obligation, wherever an ite joins it to a string) *)
let null_v = { n = "true"; x = "0"; sort = "Int" }

let nul env sort =
  if sort = "Int" then null_v
  else
    let key = "\000null " ^ sort in
    match List.assoc_opt key env.lits with
    | Some x -> { n = "true"; x; sort }
    | None -> let x = const env "null" sort in env.lits <- (key, x) :: env.lits; { n = "true"; x; sort }

(* plain digits only (int_of_string also reads 0x10, 0o7, 0b1, 1_000, which T-SQL reads otherwise) *)
let num_lit s =
  let digits = String.length s > 0 && String.for_all (fun c -> c >= '0' && c <= '9') (if s.[0] = '-' then String.sub s 1 (String.length s - 1) else s) && s <> "-" in
  if not digits then "" else
  match int_of_string_opt s with Some n when n < 0 -> Printf.sprintf "(- %d)" (-n) | Some n -> string_of_int n | None -> ""

(* a row constant of a snapshot table; its columns are made on first use. [ex] is its existence literal *)
let new_row env ~table ~label ex =
  let rid = fresh env ("r_" ^ table) in
  env.epoch <- (rid, env.writes) :: env.epoch;
  let db = if ex = "true" then "true" else const env (rid ^ "_db") "Bool" in
  if db <> "true" then axiom env (imp ex db);
  let r = { rid; table = lc table; label; db; cols = [] } in
  env.rows <- (r, ex) :: env.rows;
  r

(* the writes to [t] in a write log; an owner function per such epoch: own_T at 0, own_T_e after e writes to T *)
(* an insert ("+T") splits no epoch: it changes no existing row, and a new row's key is no existing row's (else
   the insert failed), so the keys and owners of the rows on either side of it still agree *)
let epoch_at ws t = List.length (List.filter (fun w -> w = "*" || w = lc t) ws)
let written ws = List.sort_uniq compare (List.map (fun w -> if String.length w > 1 && w.[0] = '+' then String.sub w 1 (String.length w - 1) else w) ws)
let own_name rt e = if e = 0 then "own_" ^ rt else Printf.sprintf "own_%s_%d" rt e
let own_of_row env (r : row) rt = own_name rt (epoch_at (Option.value (List.assoc_opt r.rid env.epoch) ~default:[]) rt)
let own_now env rt = own_name rt (epoch_at env.writes rt)

let row_col env r c =
  let c = lc c in
  match List.assoc_opt c r.cols with
  | Some v -> Some v
  | None -> (
      let local = String.length r.table > 0 && (r.table.[0] = '@' || r.table.[0] = '#') in
      if r.table = "@derived" || r.table = "@apply" then None else
      match List.assoc_opt r.table env.tvars with
      | Some cols -> (
          (* a declared table variable has its declared columns, no other *)
          match List.assoc_opt c (List.map (fun (n, t) -> (lc n, t)) cols) with
          | Some ty ->
              let v = value env ~nullable:true (r.rid ^ "_" ^ c) (sort_of_type (List.hd (String.split_on_char '(' ty))) in
              r.cols <- (c, v) :: r.cols;
              Some v
          | None -> None)
      | None ->
      match if local then None else Sc.find_table env.schema r.table with
      | Some tb -> (
          match Sc.column tb c with
          | Some col ->
              let v = value env ~label:(Printf.sprintf "%s.%s (%s)" tb.tname col.cname r.label) ~nullable:col.null (r.rid ^ "_" ^ c) (sort_of_type col.ctype) in
              Option.iter (note_width env v.x) (int_rank (List.hd (String.split_on_char '(' col.ctype)));
              env.tyof <- (v.x, (false, Printf.sprintf "%s.%s" tb.tname col.cname, lc (List.hd (String.split_on_char '(' col.ctype)))) :: env.tyof;
              r.cols <- (c, v) :: r.cols;
              Some v
          | None -> None)
      | None when local ->
          (* a local relation (declare @t table, #temp): no schema, nullable Int unknowns *)
          let v = value env ~nullable:true (r.rid ^ "_" ^ c) "Int" in
          r.cols <- (c, v) :: r.cols;
          Some v
      | None -> None)

(* a snapshot table a checked text touches is tenant, owned, global or global-read; any other refuses *)
let classified env t =
  List.exists
    (fun (c : I.clause) ->
      match c.c with
      | I.Tenant (t', _) | I.Owned (t', _) | I.Global { table = t'; _ } | I.Global_read { table = t'; _ } -> lc t' = lc t
      | _ -> false)
    env.policy.clauses

let policy_tables env = List.filter_map (fun (c : I.clause) -> match c.c with I.Tenant (t, _) -> Some (lc t) | I.Owned (t, _) -> Some (lc t) | _ -> None) env.policy.clauses

let login env = List.find_map (fun (c : I.clause) -> match c.c with I.Login { table; principal; matches; requires } -> Some (lc table, lc principal, matches, requires) | _ -> None) env.policy.clauses
let staff_clause env = List.find_map (fun (c : I.clause) -> match c.c with I.Staff_clause { matches; param; _ } -> Some (matches, param) | _ -> None) env.policy.clauses
let global_cols env t = List.concat_map (fun (c : I.clause) -> match c.c with I.Global_read g when lc g.table = t -> List.map lc g.columns | _ -> []) env.policy.clauses
let reads_checked env = not (List.exists (fun (c : I.clause) -> c.c = I.Reads `Unchecked) env.policy.clauses)

(* ---------- expressions ---------- *)

type st = {
  env : env;
  mutable scope : (string * row) list list;  (* innermost block first; alias (or table name) -> row *)
  mutable locals : (string * v) list;  (* SSA: the latest binding first *)
  mutable params : (string * v) list;
  mutable ident : v;  (* scope_identity(): the last inserted identity of the batch, NULL before any *)
  mutable ambiguous : (string * span) list;
  mutable obligations : obligation list;  (* reversed *)
  mutable path : string list;  (* the hypotheses of the current program point *)
  mutable outer : string list;  (* the enclosing blocks' conditions, inside a subquery *)
  mutable nullext : (string * string) list;  (* rid -> its outer-join match literal: null-extended when false *)
  mutable ended : bool;  (* throw or return ended this path *)
  mutable ctes : (string * (string list * P.q)) list;  (* the common table expressions in scope, innermost first *)
  mutable expanding : string list;  (* the CTEs being expanded: a recursive reference is an opaque row *)
  mutable cur : int * int;  (* the span of the statement being walked *)
  mutable dtypes : (string * string) list;  (* a declared local -> its declared type *)
  mutable depths : int list;  (* the scope depth (0: the current query) each resolved column came from *)
  mutable fenced : bool;  (* inside the body of a derived table that is not an APPLY: nothing outside it is visible *)
  mutable in_if : bool;  (* walking an if condition: a comparison of two types (a conversion that may fail) is refused *)
  mutable touched : string list;  (* the rows whose columns the expression being walked resolved *)
  mutable wheres : string list;  (* the where literals of the enclosing blocks whose where is being walked *)
  mutable bound : row option;  (* the row the column [resolve] last bound belongs to *)
  mutable eq_ok : P.e list;  (* the column nodes that are a direct operand of an `=` in a condition *)
  mutable vcond : P.e list;  (* the predicate nodes in value position that are a condition (iif's first argument) *)
}

and span = int * int

(* what a read of a null-extended source may be proved from. [base]: the
   program point's and enclosing blocks' hypotheses; [ofacts]: the from clause's facts, each with the rows whose
   columns it reads and, for an outer join's own fact, the row it null-extends; [leaves]: the where's top-level
   conjuncts, each with the rows it reads *)
and oj = { base : string list; ofacts : (string * string list * string option) list; leaves : (string * string list) list }

and obligation = { origin : string; ospan : span; hyps : string list; goal : unit -> string; otable : string; alt : (string list * (unit -> string)) option }
(* [alt]: a second way to discharge the obligation; the obligation is proved when either way holds *)
(* [goal] is built once the text is walked: owned() ranges over every login row of the text *)

let param st p =
  let p = lc (strip_at p) in
  match List.assoc_opt p st.params with
  | Some v -> v
  | None ->
      (* a request field: any value, NULL included; of its declared type's sort when the text is typed *)
      let declared = Option.bind st.env.ptys (List.assoc_opt p) in
      let v = value st.env ~label:("@" ^ p) ~nullable:true ("p_" ^ p) (match declared with Some ty -> sort_of_type ty | None -> "Int") in
      Option.iter (fun ty -> st.env.tyof <- (v.x, (true, "@" ^ p, ty)) :: st.env.tyof) declared;
      Option.iter (fun ty -> Option.iter (note_width st.env v.x) (int_rank ty)) declared;
      st.params <- (p, v) :: st.params;
      v

(* a param compared with a value of another sort takes that sort: re-declared once per sort. A typed
   param keeps its declared type's sort; used as another sort it is a fresh value and the batch is refused *)
let param_of_sort st p sort =
  let v = param st p in
  if v.sort = sort then v
  else if Option.bind st.env.ptys (List.assoc_opt (lc (strip_at p))) <> None then (
    refuse st.env st.cur
      (Printf.sprintf "`@%s` (line %d): its declared type `%s` is used as another type; no implicit conversion is checked" (lc (strip_at p)) (line_of st.env (fst st.cur))
         (Option.get (Option.bind st.env.ptys (List.assoc_opt (lc (strip_at p))))));
    st.env.uninterp <- true;
    value st.env ~nullable:true ("pc_" ^ lc (strip_at p)) sort)
  else
    let key = lc (strip_at p) ^ "%" ^ sort in
    match List.assoc_opt key st.params with
    | Some v -> v
    | None ->
        let v' = { v with sort; x = const st.env ~label:("@" ^ lc (strip_at p)) ("p_" ^ lc (strip_at p) ^ "_" ^ sort) sort } in
        st.params <- (key, v') :: st.params;
        v'

let fresh_v st ?(uninterp = true) base sort =
  if uninterp then st.env.uninterp <- true;
  value st.env ~nullable:true base sort

(* a column of a row; an outer-joined row is null-extended where its match literal is false *)
let col_of st r c =
  st.bound <- Some r;
  st.touched <- r.rid :: st.touched;
  match row_col st.env r c with
  | Some v -> ( match List.assoc_opt r.rid st.nullext with Some m -> Some { v with n = disj [ neg m; v.n ] } | None -> Some v)
  | None -> None

(* SQL Server's binding of a column. A qualified name: the innermost source of that alias. An
   unqualified name: the innermost query level with a source holding the column; two such sources at one level are
   ambiguous (sql/policy-ambiguous). A source whose columns the checker does not know (a table-type variable, a #temp,
   a recursive CTE reference) at a level where no known source holds the name: the name may bind there or further out,
   so the batch is refused, never resolved outward. Where a known source holds it, an unknown one holding it too is
   SQL Server's ambiguity error (the statement never runs), so binding the known one stays sound *)
(* a table's column [c]: Some for a snapshot table or a declared table variable, None where the columns are unknown
   (a table type's variable, a #temp); a recursive CTE reference (`@cte`) is unknown too *)
let table_has st t c =
  if t = "@cte" then None
  else if String.length t > 0 && (t.[0] = '@' || t.[0] = '#') then
    Option.map (fun cols -> List.exists (fun (n, _) -> lc n = c) cols) (List.assoc_opt t st.env.tvars)
  else match Sc.find_table st.env.schema t with Some tb -> Some (Sc.column tb c <> None) | None -> Some false

let known_has st (r : row) c = if r.table = "@derived" || r.table = "@apply" then Some (List.mem_assoc c r.cols) else table_has st r.table c

(* a column a known source lacks refuses the batch; it is never a fresh value *)
let no_col st (r : row) q c =
  refuse_live st.env st.cur
    (Printf.sprintf "`%s%s` (line %d): no column `%s` in `%s`" (match q with Some a -> a ^ "." | None -> "") c (line_of st.env (fst st.cur)) c r.label)

(* past the last visible level inside a fenced derived body, the name refers outside it: refused *)
let fence_out st q c =
  if st.fenced then
    refuse_live st.env st.cur
      (Printf.sprintf "`%s%s` (line %d): a derived table's body refers outside itself (not checked)" (match q with Some a -> a ^ "." | None -> "") c (line_of st.env (fst st.cur)));
  None

(* under an access escape a qualified star (an item `q.*` or a qualified star
   argument of checksum, shown as [what]) whose qualifier [q] no visible block declares is refused, as a qualified column
   is: inside a derived table's body (fenced) it refers outside itself, elsewhere it names no source. Outside an
   escape nothing (the verdicts there stay as they were: the accepted grammar, or the obligations) *)
let star_unseen st ~what q =
  if st.env.escape then
    let line = line_of st.env (fst st.cur) in
    if st.fenced then refuse_live st.env st.cur (Printf.sprintf "`%s` (line %d): a derived table's body refers outside itself (not checked)" what line)
    else refuse_live st.env st.cur (Printf.sprintf "`%s` (line %d): `%s` names no source" what line (lc q))

(* an unqualified column binds only at the query level it is written in; one that would bind at an
   enclosing level is refused (SQL Server binds such a name by rules the model does not follow: a pseudo-column, a
   derived table's sibling); a qualified name may still refer outward *)
let resolve st q c =
  let c = lc c in
  match q with
  | Some a -> (
      let a = lc a in
      let rec go d = function
        | [] ->
            (* an alias no visible source declares (SQL Server: error 4104) is refused *)
            if not st.fenced then refuse_live st.env st.cur (Printf.sprintf "`%s.%s` (line %d): `%s` names no source" a c (line_of st.env (fst st.cur)) a);
            fence_out st q c
        | blk :: outer -> (
            match List.assoc_opt a blk with
            | Some r -> (
                st.depths <- d :: st.depths;
                match col_of st r c with Some v -> Some v | None -> (if known_has st r c <> None then no_col st r q c); None)
            | None -> go (d + 1) outer)
      in
      go 0 st.scope)
  | None ->
      let outward d =
        if d > 0 then
          refuse st.env st.cur (Printf.sprintf "`%s` (line %d): an unqualified column of an enclosing query (qualify it)" c (line_of st.env (fst st.cur)))
      in
      let rec go d = function
        | [] ->
            (* no source at any level holds it, and every source's columns are known: refused *)
            if not st.fenced then refuse_live st.env st.cur (Printf.sprintf "`%s` (line %d): no column `%s` in any source" c (line_of st.env (fst st.cur)) c);
            fence_out st q c
        | blk :: outer -> (
            match List.filter (fun (_, r) -> known_has st r c = Some true) blk with
            | [ (_, r) ] -> outward d; st.depths <- d :: st.depths; col_of st r c
            | (_, r) :: _ :: _ ->
                (* an unqualified column two sources share; the first, and sql/policy-ambiguous *)
                st.ambiguous <- (c, (0, 0)) :: st.ambiguous;
                outward d;
                st.depths <- d :: st.depths;
                col_of st r c
            | [] when List.exists (fun (_, r) -> known_has st r c = None) blk ->
                refuse_live st.env st.cur (Printf.sprintf "`%s` (line %d): an unqualified column beside a relation of unknown columns" c (line_of st.env (fst st.cur)));
                None
            | [] -> go (d + 1) outer)
      in
      go 0 st.scope

(* a cast, convert or assignment to [ty] keeps the value only for a widening within the integer
   types; any other (bit, a narrower integer, a string of a width, another family) is a new value, and a NULL stays NULL *)
let coerce st ty (v : v) =
  let base = lc (String.trim (List.hd (String.split_on_char '(' ty))) in
  match int_rank base with
  | Some k when v.sort = "Int" && width st.env v.x <= k -> v
  | r ->
      if v.n = "true" then nul st.env (sort_of_type base)
      else (
        let f = fresh_v st "cast" (sort_of_type base) in
        Option.iter (note_width st.env f.x) r;
        { f with n = v.n })

let is_null_lit (v : v) = v.n = "true"

let arith o a b =
  if a.sort = "Int" && b.sort = "Int" && List.mem o [ "+"; "-"; "*" ] then Some { n = disj [ a.n; b.n ]; x = Printf.sprintf "(%s %s %s)" o a.x b.x; sort = "Int" }
  else None

(* SQL Server's type families with no lossy implicit conversion between their members *)
let family ty =
  match lc ty with
  | "tinyint" | "smallint" | "int" | "bigint" -> "integer"
  | "bit" -> "bit"
  | "char" | "varchar" | "nchar" | "nvarchar" | "text" | "ntext" | "sysname" -> "character"
  | "date" | "datetime" | "datetime2" | "smalldatetime" | "datetimeoffset" -> "date/time"
  | "decimal" | "numeric" -> "decimal"
  | "float" | "real" -> "float"
  | "money" | "smallmoney" -> "money"
  | "uniqueidentifier" -> "uniqueidentifier"
  | "binary" | "varbinary" -> "binary"
  | t -> "other " ^ t

(* a declared type's base and its parenthesised arguments, "nvarchar(5)" -> ("nvarchar", ["5"]) *)
let type_parts t =
  let t = lc (String.trim t) in
  match String.index_opt t '(', String.rindex_opt t ')' with
  | Some i, Some j when j > i -> (String.trim (String.sub t 0 i), List.map String.trim (String.split_on_char ',' (String.sub t (i + 1) (j - i - 1))))
  | _ -> (t, [])

(* a value of the declared type [src] (None: not known) passed to a procedure formal of the declared
   type [dst] reaches the body unchanged, or the exec fails. On SQL Server a string longer than the formal's
   length is cut to it without an error, an nvarchar into a varchar loses what the code page lacks, a decimal is
   rounded to the formal's scale, a time to its precision; an integer out of the formal's range fails the exec
   (error 8114), so an integer formal keeps every value it runs with *)
let lossless ~src ~dst =
  let db, da = type_parts dst in
  let sb, sa = match src with Some s -> type_parts s | None -> ("", []) in
  let len = function [ "max" ] -> None | [ n ] -> Some (Option.value (int_of_string_opt n) ~default:0) | _ -> Some 1 in
  let int_arg l i d = match List.nth_opt l i with Some n -> Option.value (int_of_string_opt n) ~default:(-1) | None -> d in
  match family db with
  | "integer" -> src <> None && family sb = "integer"
  | "character" -> (
      List.mem db [ "nvarchar"; "varchar" ]
      && (src <> None || (db = "nvarchar" && len da = None))
      && (src = None || (family sb = "character" && (db = "nvarchar" || List.mem sb [ "varchar"; "char" ])))
      && match len da, (if src = None then None else len sa) with None, _ -> true | Some n, Some m -> m <= n | Some _, None -> false)
  | "decimal" -> family sb = "integer" || (family sb = "decimal" && int_arg sa 1 0 <= int_arg da 1 0)
  | "date/time" -> sb = db && (db = "date" || int_arg sa 0 7 <= int_arg da 0 7)
  | "bit" -> sb = "bit"
  | _ -> src <> None && lc (String.trim (Option.get src)) = lc (String.trim dst)

(* a placeholder meets a column (a comparison, a set, an insert value) or a declared local: one family *)
let meet_types st ~what (a : v) (b : v) =
  match List.assoc_opt a.x st.env.tyof, List.assoc_opt b.x st.env.tyof with
  | Some (true, pl, pt), Some (false, cl, ct) | Some (false, cl, ct), Some (true, pl, pt) ->
      let fp = family pt and fc = family ct in
      if fp <> fc || String.starts_with ~prefix:"other" fp then
        refuse st.env st.cur
          (Printf.sprintf "`%s` (%s, line %d) is `%s`, `%s` is `%s`: a %s of two type families is not checked" pl what (line_of st.env (fst st.cur)) pt cl ct what)
  | _ -> ()

let cmp_b st o a b =
  meet_types st ~what:"comparison" a b;
  if is_null_lit a || is_null_lit b then { t = "false"; f = "false" }
  else if a.sort <> b.sort then (
    (* incomparable encodings: an unknown truth; in an if condition SQL Server's implicit conversion may fail,
      so it is refused *)
    if st.in_if then refuse st.env st.cur (Printf.sprintf "if:cmp-types (line %d): a comparison of two types in an if condition may fail" (line_of st.env (fst st.cur)));
    st.env.uninterp <- true;
    let t = const st.env "cmp" "Bool" and f = const st.env "cmpf" "Bool" in
    axiom st.env (neg (conj [ t; f ]));
    { t; f })
  else
    let known = conj [ neg a.n; neg b.n ] in
    let rel =
      match o with
      | "=" -> Some (Printf.sprintf "(= %s %s)" a.x b.x)
      | "<>" | "!=" -> Some (Printf.sprintf "(not (= %s %s))" a.x b.x)
      | ("<" | ">" | "<=" | ">=") when a.sort = "Int" -> Some (Printf.sprintf "(%s %s %s)" o a.x b.x)
      | "!<" when a.sort = "Int" -> Some (Printf.sprintf "(>= %s %s)" a.x b.x)
      | "!>" when a.sort = "Int" -> Some (Printf.sprintf "(<= %s %s)" a.x b.x)
      | _ -> None
    in
    match rel with
    | Some r -> { t = conj [ known; r ]; f = conj [ known; neg r ] }
    | None ->
        st.env.uninterp <- true;
        let r = const st.env "rel" "Bool" in
        { t = conj [ known; r ]; f = conj [ known; neg r ] }

let is_cmp o = List.mem o [ "="; "<>"; "!="; "<"; ">"; "<="; ">="; "!<"; "!>" ]

let local st l = List.assoc_opt (lc (strip_at l)) st.locals

(* every match over a Sql_parse type names each constructor; this one classifies an
   expression for the few places that ask only "is it a param, a column, a star" *)
let shape (e : P.e) =
  match e.e with
  | P.Prm p -> `Prm p
  | P.Col (_, c) -> `Col c
  | P.Star a -> `Star a
  | P.Sysv _ | P.Lit _ | P.Null | P.Bin _ | P.Not _ | P.And _ | P.Or _ | P.Is_null _ | P.In _ | P.In_q _ | P.Exists _ | P.Like _
  | P.Between _ | P.Call _ | P.Case _ | P.Cast _ | P.Sub _ ->
      `Other

let prm_of e = match shape e with `Prm p -> Some p | `Col _ | `Star _ | `Other -> None

(* in T-SQL a select-list item (and an output item) `'x' = expr` or `name = expr` is a
   column alias for the right-hand side, not a comparison: [alias_item] gives the alias and the value walked as an
   output value (so a login match column there is outside an equality). Only a top-level item: an `=` inside an
   argument (`iif(password = @p, 1, 0)`) stays a condition *)
let alias_item (e : P.e) =
  match e.e with
  | P.Bin ("=", { e = P.Lit (P.LStr n); _ }, v) | P.Bin ("=", { e = P.Col (None, n); _ }, v) -> Some (n, v)
  | P.Bin _ | P.Prm _ | P.Col _ | P.Star _ | P.Sysv _ | P.Lit _ | P.Null | P.Not _ | P.And _ | P.Or _ | P.Is_null _ | P.In _ | P.In_q _
  | P.Exists _ | P.Like _ | P.Between _ | P.Call _ | P.Case _ | P.Cast _ | P.Sub _ ->
      None
let is_star_item = function P.Expr (e, _) -> (match shape e with `Star _ -> true | `Prm _ | `Col _ | `Other -> false) | P.Assign _ -> false
let is_assign = function P.Assign _ -> true | P.Expr _ -> false

(* a create procedure anywhere inside a procedure body *)
let rec has_proc (s : P.st) =
  match s.st with
  | P.Proc _ -> true
  | P.Block l -> List.exists has_proc l
  | P.Try (a, b) -> List.exists has_proc (a @ b)
  | P.If (_, a, b) -> has_proc a || Option.fold ~none:false ~some:has_proc b
  | P.Declare _ | P.Declare_table _ | P.Set _ | P.Set_option _ | P.Select _ | P.Insert _ | P.Update _ | P.Delete _ | P.Merge _ | P.Tx _ | P.Return _
  | P.Throw _ | P.Exec _ | P.Unparsed _ ->
      false

let is_empty_block (s : P.st) =
  match s.st with
  | P.Block [] -> true
  | P.Block (_ :: _) | P.Declare _ | P.Declare_table _ | P.Set _ | P.Set_option _ | P.Select _ | P.Insert _ | P.Update _ | P.Delete _ | P.Merge _ | P.If _
  | P.Try _ | P.Tx _ | P.Return _ | P.Throw _ | P.Exec _ | P.Proc _ | P.Unparsed _ ->
      false

(* a value bound to a name is named by fresh constants with a defining axiom, so that a later
   use copies a name, never the term (set @a = @a + @a twenty times is forty constants, not 2^20 copies) *)
let atomic s = not (String.contains s ' ')

let share st base (v : v) =
  if atomic v.x && atomic v.n then v
  else
    let env = st.env in
    let x = if atomic v.x then v.x else (let c = const env (base ^ "_v") v.sort in axiom env (Printf.sprintf "(= %s %s)" c v.x); note_width env c (width env v.x); c) in
    let n = if atomic v.n then v.n else (let c = const env (base ^ "_vn") "Bool" in axiom env (Printf.sprintf "(= %s %s)" c v.n); c) in
    { v with x; n }

(* an unknown truth: TRUE and FALSE fresh, never both (never "never TRUE") *)
let unknown_b st base =
  st.env.uninterp <- true;
  let t = const st.env base "Bool" and f = const st.env (base ^ "f") "Bool" in
  axiom st.env (neg (conj [ t; f ]));
  { t; f }

(* The form table. A batch is provable only if every form Sql_grammar.forms finds in it has a row here
   that is not refused: the accepted language is this closed list. Exempt rows (literals, params, columns,
   and/or/not, the six comparisons, is [not] null) need no model. The visibility is observable (a wrong model of
   the form shows as a policy violation when the batch runs on a server) or blind (a wrong model leaves no trace
   on a server). The refused rows document forms that are not modelled; every form without a row is refused the
   same way. *)
type form_row = { form : string; treat : string; how : string; visibility : string }

let form_table : form_row list =
  let r form treat visibility how = { form; treat; how; visibility } in
  let x n = r n "exempt" "observable" and no n how = r n "refused" "" how in
  [ x "e:col" "resolved at the query it is written in (an unqualified name of an enclosing query, refused; a qualified one may refer outward); a relation of unknown columns at the level, or a pseudo-column: refused; a name no known source holds, or an alias no source declares: refused, never a fresh value";
    x "e:prm" "a request field: any value, NULL included"; x "e:int" "the integer"; x "e:str" "one constant per literal";
    x "e:null" "(true, _)"; x "e:and" "Kleene"; x "e:or" "Kleene"; x "e:not" "Kleene"; x "e:cmp" "= <> < > <= >= on the pair";
    x "e:is-null" "(x_n, not x_n)"; x "e:is-not-null" "(not x_n, x_n)";
    r "e:case-searched" "exact" "observable" "the first arm whose condition is TRUE";
    r "e:case-noelse" "exact" "observable" "no arm TRUE: NULL";
    r "e:exists" "over" "observable" "has => the facts of a witness row; an aggregate's row always";
    r "e:not-exists" "over" "observable" "not has";
    r "e:in-list" "exact" "observable" "or of =";
    r "e:not-in-sub" "over" "observable" "TRUE through a witness row; FALSE fresh, exclusive";
    r "e:like" "over" "observable" "an unknown pair";
    r "e:sub" "over" "observable" "a witness row's value, NULL with no row";
    r "op:concat" "over" "observable" "+ with a string literal operand: a fresh string";
    r "fn:isnull" "exact" "observable" "the first non-NULL, b converted to a's type (else fresh)";
    r "fn:nullif" "over" "observable" "fresh";
    r "fn:ltrim" "over" "observable" "fresh";
    r "fn:rtrim" "over" "observable" "fresh";
    r "fn:getutcdate" "over" "blind" "fresh";
    r "fn:scope_identity" "exact" "observable" "the batch's last identity, NULL before";
    r "cast:xml" "over" "observable" "fresh (an xml value)";
    r "xml:value" "over" "observable" "on a nodes() column only: fresh";
    r "agg:max@stmt.items" "over" "observable" "no group by: one row always; its value fresh";
    r "agg:sum@stmt.items" "over" "blind" "its value fresh";
    r "agg:max@sub.items" "over" "observable" "the subquery has its one row; its value fresh";
    r "agg:max@derived.items" "over" "observable" "its value fresh";
    r "agg:count@derived.items" "over" "blind" "its value fresh";
    r "agg:count@stmt.having" "over" "observable" "the having an unknown truth";
    r "agg:count@stmt.items" "over" "blind" "count(*) in a statement select list whose every item is one aggregate call (max, sum .. beside it too; else q:agg-shape@stmt): one row always, its rows read (obligations); its value fresh: any integer, NULL allowed";
    r "agg:min@stmt.items" "over" "observable" "min of one own column in a statement select list whose every item is one aggregate call (else q:agg-shape@stmt): one row always, its rows read (obligations); its value fresh, of the column's sort, NULL allowed";
    r "agg-arg:star" "over" "blind" "count(*)";
    r "agg-arg:int" "over" "observable" "count(1)";
    r "agg-arg:col-own" "over" "observable" "a column of the query's own source";
    r "agg-arg:col-unqualified" "over" "observable" "must resolve at the query's own level, else refused";
    r "agg-arg:expr" "over" "observable" "its columns must reach the query's own level, else refused";
    r "item:expr@stmt" "exact" "observable" "its rows read (obligations)";
    r "item:expr@exists" "exact" "observable" "existence only";
    r "item:expr@in" "exact" "observable" "the compared value";
    r "item:expr@sub" "exact" "observable" "the value";
    r "item:expr@derived" "exact" "observable" "a column of the derived row, by name";
    r "item:expr@insert" "exact" "observable" "the inserted value";
    r "item:qstar" "over" "observable" "every column of that source read";
    r "item:assign-col" "exact" "observable" "a column into a variable; may fail (no target assigned)";
    r "q:distinct@stmt" "exact" "observable" "no change to the rows read";
    r "q:top@stmt" "over" "observable" "a literal or a lone @name; rows may be fewer";
    r "q:top-param" "over" "observable" "a lone @name: rows may be fewer, the value no fact";
    r "q:order@stmt" "exact" "observable" "read only";
    r "q:group@stmt" "exact" "observable" "plain columns: a group has a row that meets the where";
    r "q:group@derived" "exact" "observable" "plain columns";
    r "q:having@stmt" "over" "observable" "with group by: rows fewer, not a fact";
    r "q:no-from@stmt" "exact" "observable" "one row of its items";
    r "q:no-from@derived" "exact" "observable" "one row of its items";
    r "mark:order-desc" "exact" "blind" "read only";
    r "mark:option-loop-join" "exact" "blind" "the plan hint `option (loop join)`: no change";
    r "src:table" "exact" "observable" "a row of the snapshot table";
    r "src:table-variable" "over" "observable" "rows of fresh values; declared columns known, a table type's unknown";
    r "src:derived" "over" "observable" "a row of what its body implies; no star; its body sees nothing outside itself";
    r "src:nodes" "over" "observable" "xml nodes() on an xml column: rows of fresh values";
    r "join:inner" "exact" "observable" "on a fact";
    r "join:left" "exact" "observable" "the right side null-extended";
    r "join:cross-apply" "exact" "observable" "as inner; its body sees the earlier sources (qualified names only)";
    r "st:select" "exact" "observable" "its rows read (obligations)";
    r "st:select-assign" "exact" "observable" "no row or a failing item: each target as it was; else one row's";
    r "st:declare" "exact" "observable" "NULL, coerced to the type";
    r "st:declare-init" "exact" "observable" "the value or, failing, NULL";
    r "st:set" "exact" "observable" "the new value or, failing, the old";
    r "st:insert" "exact" "observable" "the inserted row's owners; may fail";
    r "st:insert-no-columns" "exact" "observable" "the snapshot's column order";
    r "st:insert-values" "exact" "observable" "one row";
    r "st:insert-select" "over" "observable" "one arbitrary selected row";
    r "st:insert-table-variable" "over" "observable" "a local relation: nothing obliged; scope_identity() any value after it";
    r "st:update" "exact" "observable" "the target row owned, the new owners";
    r "st:update-from" "exact" "observable" "the target a row of the from";
    r "st:delete" "exact" "observable" "the target row owned";
    r "st:if" "exact" "observable" "the branch condition's t";
    r "st:if-else" "exact" "observable" "t / not t";
    r "st:block" "exact" "observable" "in order";
    r "st:throw" "exact" "observable" "ends the batch: only a literal number >= 50000, a string literal, a literal state 0..255";
    r "st:exec" "over" "observable" "a contract: requires proved; no contract unproved";
    r "st:proc" "exact" "observable" "a contract's body under its requires; its formals' types through the type rows";
    r "type:int" "exact" "observable" "Int";
    r "type:bigint" "exact" "observable" "Int of bigint width: a local only (a formal is formal:bigint); kept by coerce, narrowed to an int column or formal as any wider integer (a fresh value, or the exec fails: lossless)";
    r "type:nvarchar" "over" "observable" "Str";
    (* A table type is user-defined, so the closed list must name each one it accepts: dbo.id_list is the only
       table type modelled, and any other table type has no row and is refused. The checker does not know its
       columns. *)
    r "type:dbo.id_list" "over" "blind" "a table type: columns unknown";
    no "q:group-expr" "rollup, cube, grouping sets, an expression";
    no "q:no-from@sub" "an aggregate of outer columns";
    no "fn:user" "a user function, a method not on an xml column";
    no "item:assign-expr" "select-assign of a failing expression";
    no "q:multi-assign" "several targets"; no "st:set-sub" "set @v = (select ..)"; no "st:return" "return";
    no "st:throw-args" "a throw other than a literal number >= 50000, a string literal, a literal state 0..255";
    no "if:*" "in an if condition, any form outside Sql_grammar.if_safe (a scalar subquery, a cast, arithmetic, a function, an outer join ..), and a comparison of two types: may raise an error that skips both branches under XACT_ABORT OFF";
    no "e:between" "between"; no "e:in-sub" "in (select ..)"; no "e:not-in-list" "not in (..)"; no "e:star" "a star outside an item";
    no "sysv:identity" "@@identity"; no "sysv:rowcount" "@@rowcount"; no "cast:int" "cast to int"; no "cast:bit" "cast to bit";
    no "cast:tinyint" "cast to tinyint"; no "cast:varchar" "cast to varchar"; no "op:+" "+ (arithmetic)"; no "op:-" "-"; no "op:*" "*";
    no "op:/" "/"; no "op:%" "%"; no "fn:coalesce" "coalesce";
    no "join:right" "right join"; no "join:full" "full join"; no "join:cross" "cross join"; no "join:outer-apply" "outer apply";
    no "q:cte" "with"; no "q:cte-cols" "a CTE column list"; no "q:for-json@stmt" "for json"; no "q:setop" "union, except, intersect";
    no "q:top@exists" "top in a subquery"; no "q:distinct@sub" "distinct in a subquery"; no "item:star" "select *";
    no "st:output" "output"; no "st:exec-rc" "exec @rc ="; no "st:exec-output" "an output argument";
    no "st:exec-positional" "a positional argument"; no "st:proc-output" "an output formal"; no "st:delete-from" "delete .. from";
    no "st:update-set-local" "set @v = in an update"; no "st:declare-table" "declare @t table (..)";
    no "st:insert-values-rows" "values (..), (..)"; no "src:function" "a table-valued function"; no "src:cte-ref" "a CTE reference";
    no "src:dbo-table" "a dbo.-qualified name"; no "src:temp" "a #temp table"; no "st:update-derived-target" "an update through a derived table";
    no "st:update-variable-target" "an update of a table variable"; no "e:decimal" "a decimal literal"; no "op:neg" "unary minus";
    no "e:pred-value" "a predicate as a value"; no "e:value-cond" "a value as a condition"; no "agg-arg:col-outer" "an outer column in an aggregate";
    no "q:agg-shape@stmt" "count or min in a select list with an item that is not one aggregate call, a count of other than *, a min of other than one own column, or with group by, having, order by, distinct or top";
    no "q:agg-mix@stmt" "an aggregate beside a column outside every aggregate, no group by: SQL Server's error 8120"; no "formal:bigint" "a bigint procedure formal";
    r "st:set-rowcount" "over" "blind" "set @l = @@rowcount right after an insert, update or delete with no output, @l an int local declared with no initialiser or 0: a fresh integer";
    r "st:select-counts" "exact" "blind" "a statement select with no from whose every item is a count local with an alias: one row of their values";
    no "st:set-rowcount-misplaced" "@@rowcount set into a local other than right after an insert, update or delete with no output, or into a local not declared int with no initialiser or 0";
    no "e:count-local" "a count local anywhere but st:select-counts, or assigned other than from @@rowcount";
    no "st:select-counts-misplaced" "a count select other than the one last statement of the list holding the count sets, or not listing each count local of that list once, in declaration order, as c1 .. cn; a list of count sets with none; a count local set twice";
    no "mark:agg-distinct" "count(distinct ..)"; no "mark:select-all" "select all"; no "mark:order-asc" "asc";
    no "mark:option" "a query hint other than `loop join` (table hints, nolock)"; no "st:set-option" "not in the statement allowlist"; no "st:merge" "not in the statement allowlist"; no "st:try" "not in the statement allowlist"; no "st:tx" "not in the statement allowlist"; no "st:unparsed" "not in the statement allowlist" ]

let modelled = List.filter_map (fun r -> if r.treat = "refused" then None else Some r.form) form_table

(* every form of the batch has a row that is not refused, else the batch is refused *)
let grammar env (sts : P.st list) =
  let seen = Hashtbl.create 16 in
  List.iter
    (fun (f, (sp : P.span)) ->
      let line = line_of env (fst sp) in
      if (not (List.mem f modelled)) && not (Hashtbl.mem seen (f, line)) then (
        Hashtbl.replace seen (f, line) ();
        refuse env sp (Printf.sprintf "`%s` (line %d): not in the accepted grammar" f line)))
    (Sql_grammar.forms sts)

(* under an access escape a match column of the login table (the login and staff
   clauses' match columns: who signs in, with what) stands only as a direct operand of an `=` in a condition (`password
   = @password`, an `in` list) whose other side is a placeholder or a literal; anywhere else (a select list at any depth, an assignment, a set, an argument, an
   order, another comparison) it may carry the value out: refused. Outside an escape this adds nothing *)
let login_table st = match I.match_cols st.env.policy with Some (lt, cols) -> Some (lt, cols) | None -> None

let login_out st ~what (r : row) c =
  match login_table st with
  | Some (lt, cols) when st.env.escape && r.table = lt && List.mem (lc c) cols ->
      refuse_live st.env st.cur
        (Printf.sprintf "`%s.%s` (line %d): a login match column %s" lt (lc c) (line_of st.env (fst st.cur)) what)
  | _ -> ()

(* the date part of datediff and its family is a keyword, not a column; under an access escape it is not resolved
   (outside one the function is refused by the accepted grammar and the word stays as it was walked) *)
let date_fns = [ "datediff"; "datediff_big"; "dateadd"; "datepart"; "datename"; "datetrunc"; "date_bucket" ]

let date_parts =
  [ "year"; "yy"; "yyyy"; "quarter"; "qq"; "q"; "month"; "mm"; "m"; "dayofyear"; "dy"; "y"; "day"; "dd"; "d"; "week"; "wk"; "ww";
    "weekday"; "dw"; "w"; "hour"; "hh"; "minute"; "mi"; "n"; "second"; "ss"; "s"; "millisecond"; "ms"; "microsecond"; "mcs";
    "nanosecond"; "ns"; "iso_week"; "isowk"; "isoww"; "tzoffset"; "tz" ]

let rec ev st ?sort (e : P.e) : v =
  match e.e with
  | P.Prm p -> ( match local st p with Some v -> v | None -> ( match sort with Some s -> param_of_sort st p s | None -> param st p))
  | P.Col (q, c) -> (
      st.bound <- None;
      let v = resolve st q c in
      (match st.bound with Some r when not (List.memq e st.eq_ok) -> login_out st ~what:"outside an equality" r c | _ -> ());
      match v with Some v -> v | None -> fresh_v st ("col_" ^ c) (Option.value sort ~default:"Int"))
  | P.Lit (P.LNum s) -> ( match num_lit s with "" -> fresh_v st "num" "Dec" | x -> { n = "false"; x; sort = "Int" })
  | P.Lit (P.LStr s) -> { n = "false"; x = str_lit st.env s; sort = "Str" }
  | P.Null -> nul st.env (Option.value sort ~default:"Int")
  | P.Sysv "identity" -> identity st (Option.value sort ~default:"Int")
  | P.Sysv _ -> fresh_v st ~uninterp:false "sys" "Int"
  | P.Bin (o, a, b) when not (is_cmp o) -> (
      let a = ev st ?sort a in
      let b = ev st ~sort:a.sort b in
      match arith o a b with Some v -> join_width st.env v.x [ a.x; b.x ]; v | None -> fresh_v st "op" a.sort)
  | P.Call (f, args) -> call st ?sort (lc f) args
  | P.Case (subj, arms, els) ->
      let conds = List.map (fun (w, _) -> match subj with Some s -> cmp_b st "=" (ev st s) (ev st w) | None -> eb st w) arms in
      (* an arm's subquery is obliged whatever the arm's condition *)
      let vals = List.map (fun (_, x) -> ev st ?sort x) arms in
      let sort = match vals with v :: _ -> v.sort | [] -> Option.value sort ~default:"Int" in
      let els = match els with Some x -> ev st ~sort x | None -> nul st.env sort in
      (* the first arm whose condition is TRUE, else the else value *)
      let r =
        List.fold_right2
          (fun (c : b) (v : v) (acc : v) -> if v.sort <> acc.sort then fresh_v st "case" sort else { n = ite c.t v.n acc.n; x = ite c.t v.x acc.x; sort })
          conds vals els
      in
      join_width st.env r.x (List.map (fun (v : v) -> v.x) (vals @ [ els ]));
      r
  | P.Cast (x, ty) -> coerce st ty (ev st x)
  | P.Sub q -> (
      match subquery st q with
      | has, v :: _ -> { v with n = disj [ neg has; v.n ] }
      | _, [] -> fresh_v st "sub" "Int")
  | P.Star _ -> fresh_v st ~uninterp:false "star" "Int"
  | P.Bin _ | P.Not _ | P.And _ | P.Or _ | P.Is_null _ | P.In _ | P.In_q _ | P.Exists _ | P.Like _ | P.Between _ ->
      (* a predicate in value position (rare in T-SQL): an opaque value; its subqueries still walked.
         Under an access escape one that is no condition (iif's first argument is one) is walked as values, so a
         login match column in it is outside an equality (`select @v = 'x' = password`, `'x' = password as y`, an
         order by): SQL Server rejects these forms, the parser takes them *)
      if st.env.escape && not (List.memq e st.vcond) then vpred st e else ignore (eb st e);
      fresh_v st "pv" "Int"

(* a predicate in value position under an access escape: each operand a value (no `=` shelters a column), each
   subquery walked as a subquery *)
and vpred st (e : P.e) =
  let v x = ignore (ev st x) in
  match e.e with
  | P.Bin (o, a, b) when is_cmp o -> v a; v b
  | P.And (a, b) | P.Or (a, b) -> vpred st a; vpred st b
  | P.Not a -> vpred st a
  | P.Is_null (x, _) -> v x
  | P.In (x, l, _) -> List.iter v (x :: l)
  | P.In_q (x, q, _) -> v x; ignore (subquery st q)
  | P.Exists q -> ignore (subquery st q)
  | P.Like (a, b, _) -> v a; v b
  | P.Between (x, lo, hi) -> List.iter v [ x; lo; hi ]
  | P.Bin _ | P.Prm _ | P.Col _ | P.Call _ | P.Case _ | P.Sub _ | P.Cast _ | P.Lit _ | P.Sysv _ | P.Null | P.Star _ -> v e

and identity st sort = if st.ident.sort = sort || st.ident.n = "true" then { st.ident with sort = st.ident.sort } else fresh_v st "ident" sort

and call st ?sort f args =
  star_arg st f args;
  match f, args with
  | ("isnull" | "coalesce"), a :: rest when rest <> [] ->
      let a = ev st ?sort a in
      List.fold_left
        (fun (acc : v) b ->
          let b = ev st ~sort:acc.sort b in
          (* in an if condition, b converted to a's type (another family, a wider integer) may fail *)
          if st.in_if && (b.sort <> acc.sort || (f = "isnull" && (b.sort <> "Int" || width st.env b.x > width st.env acc.x))) then
            refuse st.env st.cur (Printf.sprintf "if:isnull-types (line %d): a conversion in an if condition may fail" (line_of st.env (fst st.cur)));
          (* isnull(a, b) is of a's type: b is converted to it (a narrower integer, a shorter string):
             then b's value is not kept *)
          let b = if f = "isnull" && (b.sort <> "Int" || width st.env b.x > width st.env acc.x) then { (fresh_v st "isnull" b.sort) with n = b.n } else b in
          if b.sort <> acc.sort then fresh_v st "coalesce" acc.sort
          else (let r = { n = conj [ acc.n; b.n ]; x = ite acc.n b.x acc.x; sort = acc.sort } in join_width st.env r.x [ acc.x; b.x ]; r))
        a rest
  | "scope_identity", [] -> identity st (Option.value sort ~default:"Int")
  | f, args when List.mem f Sql_grammar.aggregates ->
      (* an aggregate whose argument names a column of an enclosing query is that query's aggregate
         (all outer) or SQL Server's error 8124 (mixed): refused, so an aggregate here is always this query's own *)
      let d0 = st.depths in
      st.depths <- [];
      let vs = List.map (fun a -> ev st a) args in
      if List.exists (fun d -> d > 0) st.depths then
        refuse st.env st.cur (Printf.sprintf "`%s(..)` (line %d): an aggregate of an outer query's column" f (line_of st.env (fst st.cur)));
      st.depths <- d0;
      (* min's value is of its column's sort, fresh (NULL with no row or every value NULL) *)
      let sort = match f, vs with "min", [ (v : v) ] when sort = None -> Some v.sort | _ -> sort in
      fresh_v st ("f_" ^ f) (Option.value sort ~default:"Int")
  | _ ->
      (* every other built-in: an uninterpreted value; its arguments are still read. A dotted name other than an xml
         method is a user function, which may read a policy table unseen: refused *)
      (match String.rindex_opt f '.' with
       | Some i when not (List.mem (String.sub f (i + 1) (String.length f - i - 1)) [ "value"; "exist"; "query" ]) ->
           refuse_live st.env st.cur (Printf.sprintf "`%s(..)` (line %d): a user function is not checked" f (line_of st.env (fst st.cur)))
       | Some _ | None -> ());
      let args =
        match args with
        | { P.e = P.Col (None, w); _ } :: rest when st.env.escape && List.mem f date_fns && List.mem (lc w) date_parts -> rest
        | _ -> args
      in
      (* iif's first argument is a condition: a login equality there stands, as in a case when *)
      (match f, args with "iif", c :: _ -> st.vcond <- c :: st.vcond | _ -> ());
      List.iter (fun a -> ignore (ev st a)) args;
      fresh_v st ("f_" ^ f) (Option.value sort ~default:"Int")

(* under an access escape a star argument (checksum or binary_checksum of a star, bare or
   qualified) is a value computed over every column of its rows, the login match columns included: refused when a
   source of the login table is in scope (a qualified star: when its alias names one); a bare star counted by count
   or count_big counts rows and stands. Outside an escape nothing *)
and star_arg st f args =
  match login_table st with
  | Some (lt, _) when st.env.escape ->
      List.iter
        (fun (a : P.e) ->
          match a.e with
          | P.Star q when not (q = None && (f = "count" || f = "count_big")) ->
              let srcs = List.concat st.scope in
              (* a qualified star argument whose qualifier no visible block declares (inside a
                 derived body, an outer row) is refused *)
              (match q with
               | Some a when not (List.mem_assoc (lc a) srcs) -> star_unseen st ~what:(Printf.sprintf "%s(%s.*)" f (lc a)) a
               | Some _ | None -> ());
              if List.exists (fun (al, (r : row)) -> r.table = lt && (q = None || Some al = Option.map lc q)) srcs then
                refuse_live st.env st.cur
                  (Printf.sprintf "`%s(%s*)` (line %d): a star argument over the login table" f
                     (match q with Some a -> lc a ^ "." | None -> "")
                     (line_of st.env (fst st.cur)))
          | _ -> ())
        args
  | _ -> ()

(* [leaf], given, is told each top-level conjunct's truth and the rows whose columns it reads (the
   outer-join rule drops the conjuncts that read a null-extended source) *)
and eb ?leaf st (e : P.e) : b =
  match e.e, leaf with
  | P.And (a, b), _ ->
      (* a subquery in a conjunct matters only where the other conjunct holds: k names b's truth *)
      let k = const st.env "conj" "Bool" in
      let o = st.outer in
      st.outer <- k :: o;
      let a' = eb ?leaf st a in
      st.outer <- a'.t :: o;
      let b' = eb ?leaf st b in
      st.outer <- o;
      axiom st.env (Printf.sprintf "(= %s %s)" k b'.t);
      band a' b'
  | _, Some f ->
      let t0 = st.touched in
      st.touched <- [];
      let r = eb st e in
      let t = st.touched in
      st.touched <- t @ t0;
      f r t;
      r
  | _, None -> eb_node st e

and eb_node st (e : P.e) : b =
  match e.e with
  | P.And _ -> eb st e
  | P.Or (a, b) -> bor (eb st a) (eb st b)
  | P.Not a -> bnot (eb st a)
  | P.Bin (o, a, b) when is_cmp o ->
      (* under an access escape a column stands in an `=` only against a placeholder or a
         literal (`a.password = b.password` would tell which accounts share a password) *)
      let other_ok (y : P.e) = (not st.env.escape) || (match y.e with P.Prm _ | P.Lit _ -> true | _ -> false) in
      if o = "=" then
        st.eq_ok <- List.filter (fun (x : P.e) -> match x.e with P.Col _ -> true | _ -> false) ((if other_ok b then [ a ] else []) @ if other_ok a then [ b ] else []) @ st.eq_ok;
      let a', b' = (ev st a, ev st b) in
      (* a parameter takes the other side's sort *)
      let a' = match prm_of a with Some _ when a'.sort <> b'.sort -> ev st ~sort:b'.sort a | Some _ | None -> a' in
      let b' = match prm_of b with Some _ when a'.sort <> b'.sort -> ev st ~sort:a'.sort b | Some _ | None -> b' in
      cmp_b st o a' b'
  | P.Is_null (x, isnull) -> let v = ev st x in if isnull then { t = v.n; f = neg v.n } else { t = neg v.n; f = v.n }
  | P.In (x, l, negd) ->
      (* one item that is no placeholder or literal and the tested column is outside an equality (its first
         `=` would otherwise mark it as standing for every item) *)
      if st.env.escape && not (List.for_all (fun (y : P.e) -> match y.e with P.Prm _ | P.Lit _ -> true | _ -> false) l) then ignore (ev st x);
      let r = List.fold_left (fun acc y -> bor acc (eb st { e with e = P.Bin ("=", x, y) })) { t = "false"; f = "true" } l in
      if negd then bnot r else r
  | P.In_q (x, q, negd) ->
      let has, items = subquery st q in
      let r =
        match items, List.exists is_star_item q.items with
        | [ v ], false ->
            let xv = ev st ~sort:v.sort x in
            let c = cmp_b st "=" xv v in
            (* TRUE only through a row that matches; FALSE (no row matches, none NULL) is a fresh truth, never
               "never": a not in is then as unknown as the in *)
            let u = unknown_b st "in_f" in
            axiom st.env (neg (conj [ conj [ has; c.t ]; u.f ]));
            { t = conj [ has; c.t ]; f = u.f }
        | ([] | _ :: _), _ ->
            (* a star or several columns: an unknown truth *)
            ignore (ev st x);
            unknown_b st "in_u"
      in
      if negd then bnot r else r
  | P.Exists q -> let has, _ = subquery st q in { t = has; f = neg has }
  | P.Like (a, b, _) | P.Bin (_, a, b) ->
      ignore (ev st a); ignore (ev st b);
      unknown_b st "like"
  | P.Between (x, lo, hi) -> band (eb st { e with e = P.Bin (">=", x, lo) }) (eb st { e with e = P.Bin ("<=", x, hi) })
  | P.Prm _ | P.Col _ | P.Call _ | P.Case _ | P.Sub _ | P.Cast _ | P.Lit _ | P.Sysv _ | P.Null | P.Star _ ->
      (* a value as a condition: no T-SQL condition (a syntax error); an unknown truth all the same *)
      ignore (ev st e);
      unknown_b st "vcond"

and has_agg (e : P.e) =
  match e.e with
  | P.Call (f, args) -> List.mem (lc f) [ "count"; "count_big"; "sum"; "min"; "max"; "avg"; "string_agg"; "stdev"; "stdevp"; "var"; "varp"; "checksum_agg"; "grouping"; "grouping_id"; "approx_count_distinct" ] || List.exists has_agg args
  | P.Bin (_, a, b) | P.And (a, b) | P.Or (a, b) | P.Like (a, b, _) -> has_agg a || has_agg b
  | P.Not a | P.Is_null (a, _) | P.Cast (a, _) -> has_agg a
  | P.Between (a, b, c) -> has_agg a || has_agg b || has_agg c
  | P.In (a, l, _) -> List.exists has_agg (a :: l)
  | P.In_q (a, _, _) -> has_agg a
  | P.Case (s, arms, el) -> List.exists has_agg (Option.to_list s @ List.concat_map (fun (a, b) -> [ a; b ]) arms @ Option.to_list el)
  | P.Col _ | P.Prm _ | P.Sysv _ | P.Lit _ | P.Null | P.Star _ | P.Sub _ | P.Exists _ -> false

(* an aggregate select with no group by returns one row whatever rows match (`One); with a having
   or a top, zero or one (`Zero_one); else a row of it is a row of its from clause that meets its where (`Rows) *)
and agg_kind (q : P.q) =
  let agg = List.exists (function P.Expr (e, _) | P.Assign (_, e) -> has_agg e) q.items || List.exists has_agg q.order in
  match q.group, q.having with
  | _, (Some _ | None) when q.for_json -> `Json
  | _ :: _, (Some _ | None) -> `Rows
  | [], Some _ -> `Zero_one
  | [], None -> if not agg then `Rows else if q.top = None then `One else `Zero_one

(* a query's rows exist when [has]. `Rows: has => its conditions (a skolem witness). An aggregate: its one row
   tells nothing of the from clause's rows, which exist only under a literal of their own *)
and existence st ~base (q : P.q) =
  let has = const st.env base "Bool" in
  match agg_kind q with
  | `Rows ->
      let facts, items, assigns = block st ~ex:has q in
      axiom st.env (imp has facts);
      (has, items, assigns)
  | (`One | `Zero_one) as k ->
      let rows = const st.env (base ^ "_rows") "Bool" in
      let facts, items, assigns = block st ~ex:rows q in
      axiom st.env (imp rows facts);
      if k = `One then axiom st.env has;
      (has, items, assigns)
  | `Json ->
      (* a for json select is one text of its rows, or none: its existence free, its value a fresh string *)
      let rows = const st.env (base ^ "_rows") "Bool" in
      let facts, items, assigns = block st ~ex:rows q in
      axiom st.env (imp rows facts);
      (has, List.map (fun (n, _) -> (n, fresh_v st "json" "Str")) items, assigns)

and subquery st q =
  let has, items, _ = existence st ~base:"has" q in
  (has, List.map snd items)

(* names: a 1-part or dbo.-qualified name of the snapshot; a 3- or 4-part name, another schema
   or a name the snapshot lacks may be a policy table (a synonym, a view, another database): the batch is refused *)
and table_name st n =
  let n = lc n in
  let t = if String.length n > 4 && String.sub n 0 4 = "dbo." then String.sub n 4 (String.length n - 4) else n in
  let line = line_of st.env (fst st.cur) in
  if String.length t > 0 && (t.[0] = '@' || t.[0] = '#') then t
  else if String.contains t '.' then (refuse_live st.env st.cur (Printf.sprintf "`%s` (line %d): only a 1-part or dbo. name is checked" n line); t)
  else if Sc.find_table st.env.schema t = None then (refuse_live st.env st.cur (Printf.sprintf "`%s` (line %d): not in the schema snapshot" n line); t)
  else if not (classified st.env t) then (refuse st.env st.cur (Printf.sprintf "`%s` (line %d): no tenant, owned or global clause of the policy classifies it" n line); t)
  else t

(* the columns of a derived table or a CTE are its items by name (or the CTE's column
   list by position); a star among them, or a column list of another length, is refused, never guessed *)
and derived_cols st ~cols (q : P.q) =
  let line = line_of st.env (fst q.qspan) in
  if List.exists is_star_item q.items then refuse st.env st.cur (Printf.sprintf "a star in a derived table or CTE (line %d): its columns are not checked" line)
  else if cols <> [] && List.length cols <> List.length q.items then
    refuse st.env st.cur (Printf.sprintf "a CTE column list (line %d): %d names for %d columns" line (List.length cols) (List.length q.items))

and source st ?(lateral = false) ~ex (s : P.src) =
  match s with
  | P.Tbl (n, a) when (not (String.contains n '.')) && List.mem_assoc (lc n) st.ctes ->
      (* a CTE shadows the schema table of its name: a row of what its body implies, no table row and no witness;
         its body evaluated again per reference (each an arbitrary row), its reads obliged once, where it is defined *)
      let n = lc n in
      let a = Option.value a ~default:n in
      if List.mem n st.expanding then ((a, new_row st.env ~table:"@cte" ~label:a ex), "true")
      else
        let cols, cq = List.assoc n st.ctes in
        derived_cols st ~cols cq;
        let obs = st.obligations and exp0 = st.expanding in
        st.expanding <- n :: exp0;
        let h, items, _ = existence st ~base:"has_cte" cq in
        st.expanding <- exp0;
        st.obligations <- obs;
        let r = new_row st.env ~table:"@derived" ~label:a ex in
        r.cols <- List.mapi (fun i (c, v) -> (lc (Option.value (List.nth_opt cols i) ~default:c), v)) items;
        ((a, r), h)
  | P.Tbl (n, a) ->
      let t = table_name st n in
      let r = new_row st.env ~table:t ~label:(Option.value a ~default:t) ex in
      ((Option.value a ~default:t, r), "true")
  | P.Derived (q, a) ->
      derived_cols st ~cols:[] q;
      (* a derived table that is not an APPLY sees neither its FROM siblings nor the enclosing
         queries: its body is built with no level visible, fenced *)
      let scope0 = st.scope and fenced0 = st.fenced in
      if not lateral then (st.scope <- []; st.fenced <- true);
      let h, items, _ = Fun.protect ~finally:(fun () -> st.scope <- scope0; st.fenced <- fenced0) (fun () -> existence st ~base:"has_d" q) in
      let r = new_row st.env ~table:"@derived" ~label:a ex in
      r.cols <- List.map (fun (n, v) -> (lc n, v)) items;
      ((a, r), h)
  | P.Apply (f, args, a, cols) ->
      (* only the xml nodes() method: a table-valued function may read a policy table unseen *)
      let f' = lc f in
      if not (String.length f' > 6 && String.sub f' (String.length f' - 6) 6 = ".nodes") then
        refuse_live st.env st.cur (Printf.sprintf "`%s(..)` (line %d): a table-valued function is not checked" f (line_of st.env (fst st.cur)));
      List.iter (fun x -> ignore (ev st x)) args;
      let a = Option.value a ~default:f in
      (* its columns are its column aliases, no other; their values fresh *)
      let r = new_row st.env ~table:"@apply" ~label:a ex in
      r.cols <- List.map (fun c -> (lc c, value st.env ~nullable:true (r.rid ^ "_" ^ lc c) "Int")) cols;
      ((a, r), "true")

(* an outer join null-extends a side where its match literal is false: its columns read NULL and it is no witness *)
and nullify st (r : row) m =
  let m' = match List.assoc_opt r.rid st.nullext with Some m0 -> conj [ m0; m ] | None -> m in
  st.nullext <- (r.rid, m') :: List.remove_assoc r.rid st.nullext;
  st.env.rows <- List.map (fun ((r' : row), ex) -> if r'.rid = r.rid then (r', conj [ ex; m ]) else (r', ex)) st.env.rows

(* the from clause: its facts in order and its rows. A left join (outer apply) null-extends the joined row, a
   right join the earlier rows, a full join both; the facts of a null-extended side hold only where it matched *)
and from_clause st ~ex push from =
  match from with
  | None -> ([], [])
  | Some (s, joins) ->
      (* each fact with the rows whose columns it reads; an outer join's own fact names its row *)
      let track f = let t0 = st.touched in st.touched <- []; let x = f () in let t = st.touched in st.touched <- t @ t0; (x, t) in
      let (b, f), t = track (fun () -> source st ~ex s) in
      push b;
      let facts = ref [ (f, t, None) ] and rows = ref [ snd b ] in
      List.iter
        (fun (j : P.join) ->
          let (b, f), ts = track (fun () -> source st ~lateral:(j.kind = "cross-apply" || j.kind = "outer-apply") ~ex j.src) in
          push b;
          let on, ton = track (fun () -> match j.on with Some e -> (eb st e).t | None -> "true") in
          let earlier = !rows and before = conj (List.rev_map (fun (f, _, _) -> f) !facts) in
          rows := snd b :: !rows;
          let all = List.map (fun (r : row) -> r.rid) !rows in
          let lit () = const st.env "match" "Bool" in
          match j.kind with
          | "left" | "outer-apply" ->
              let m = lit () in
              nullify st (snd b) m;
              facts := (imp m (conj [ f; on ]), ts @ ton, Some (snd b).rid) :: !facts
          | "right" ->
              (* refused; no own fact, so a read of a null-extended row here has only way (b) *)
              let m = lit () in
              List.iter (fun r -> nullify st r m) earlier;
              facts := [ (conj [ f; imp m on ], all, None); (imp m before, all, None) ]
          | "full" ->
              let ml = lit () and mr = lit () in
              List.iter (fun r -> nullify st r ml) earlier;
              nullify st (snd b) mr;
              facts := List.map (fun x -> (x, all, None)) [ disj [ ml; mr ]; imp (conj [ ml; mr ]) on; imp mr f; imp ml before ]
          | "inner" | "cross" | "cross-apply" -> facts := (conj [ f; on ], ts @ ton, None) :: !facts
          | k ->
              (* the parser makes no other join kind; one it someday makes is refused until modelled *)
              refuse st.env st.cur (Printf.sprintf "a `%s` join (line %d): not checked" k (line_of st.env (fst st.cur))))
        joins;
      (List.rev !facts, !rows)

and block st ~ex (q : P.q) : string * (string * v) list * (string * v) list =
  let saved = st.scope and saved_outer = st.outer and saved_ctes = st.ctes in
  List.iter (fun (n, cols, cq) -> ignore (block st ~ex:(const st.env "has_cte" "Bool") cq); st.ctes <- (lc n, (cols, cq)) :: st.ctes) q.ctes;
  st.scope <- [] :: st.scope;
  let push b = match st.scope with blk :: rest -> st.scope <- (b :: blk) :: rest | [] -> st.scope <- [ [ b ] ] in
  let fl, ml = from_clause st ~ex push q.from in
  let facts = ref (List.rev_map (fun (f, _, _) -> f) fl) and mine = ref ml in
  let w = const st.env "w" "Bool" in
  st.outer <- conj (List.rev !facts) :: w :: saved_outer;
  let leaves = ref [] in
  (match q.where with
   | Some e ->
       let w0 = st.wheres in
       st.wheres <- w :: w0;
       let r = Fun.protect ~finally:(fun () -> st.wheres <- w0) (fun () -> eb ~leaf:(fun b t -> leaves := (b.t, t) :: !leaves) st e) in
       axiom st.env (Printf.sprintf "(= %s %s)" w r.t)
   | None -> axiom st.env w);
  let facts = conj (List.rev !facts @ [ w ]) in
  st.outer <- facts :: saved_outer;
  Option.iter (fun e -> ignore (ev st e)) q.top;
  List.iter (fun e -> ignore (ev st e)) q.group;
  (* an aggregate without group by yields its row whatever the rows: its having,
     order and select list's subqueries are obliged without this block's facts *)
  (match agg_kind { q with for_json = false } with `One | `Zero_one | `Json -> st.outer <- saved_outer | `Rows -> ());
  List.iter (fun e -> ignore (ev st e)) q.order;
  Option.iter (fun e -> ignore (eb st e)) q.having;
  (* select @a = x, @b = @a: each assignment binds left to right (restored after the items) *)
  let items = ref [] and assigns = ref [] and locals0 = st.locals in
  List.iter
    (function
      | P.Expr (e, None) when alias_item e <> None ->
          (* `alias = value`: the value is the item *)
          let n, v = Option.get (alias_item e) in
          items := (n, ev st v) :: !items
      | P.Expr (e, a) -> (
          match shape e, a with
          | `Star a, _ ->
              (* a star of a select's own rows: read, every column (its value is no one item: see derived_cols) *)
              List.iter (fun (al, r) -> if a = None || Option.map lc a = Some al then (
                (* a star over the login table returns its match columns *)
                (match login_table st with Some (_, c :: _) -> login_out st ~what:"under a star" r c | _ -> ());
                match Sc.find_table st.env.schema r.table with Some tb -> List.iter (fun (c : Sc.column) -> ignore (row_col st.env r c.cname)) tb.columns | None -> ()))
                (* a qualified star's qualifier is resolved through every enclosing block,
                   the nearest first (`(select c.* for json path)` over an outer `accounts c`), as a qualified column
                   is; an unqualified star is of its own block's rows *)
                (match a with
                 | None -> List.hd st.scope
                 | Some q -> (
                     match List.find_opt (fun blk -> List.mem_assoc (lc q) blk) st.scope with
                     | Some blk -> blk
                     | None ->
                         (* a qualifier no visible block declares is refused under the escape,
                            as a qualified column's is (a fenced derived body's outer row, an unknown alias) *)
                         star_unseen st ~what:(lc q ^ ".*") q;
                         []))
          | (`Prm _ | `Col _ | `Other), Some n -> items := (n, ev st e) :: !items
          | `Col c, None -> items := (c, ev st e) :: !items
          | (`Prm _ | `Other), None -> items := ("", ev st e) :: !items)
      | P.Assign (l, e) ->
          let v = ev st e in
          assigns := (lc (strip_at l), v) :: !assigns;
          st.locals <- (lc (strip_at l), v) :: st.locals)
    q.items;
  st.locals <- locals0;
  (* union, except, intersect anywhere refuse the batch; the second
     arm is still walked for its reads *)
  Option.iter
    (fun (o, q2) ->
      refuse st.env st.cur (Printf.sprintf "`%s` (line %d): a set operator is not checked" o (line_of st.env (fst q2.P.qspan)));
      ignore (block st ~ex q2))
    q.setop;
  (* every row of this and the enclosing blocks exists here; an outer-joined row only where it matched *)
  let selfs = List.filter (fun r -> not (List.mem_assoc r.rid st.nullext)) (List.concat_map (List.map snd) st.scope) in
  st.scope <- saved;
  st.outer <- saved_outer;
  st.ctes <- saved_ctes;
  let oj = { base = st.path @ saved_outer; ofacts = fl; leaves = !leaves } in
  (* a read obligation assumes the existence of every source row of its own block that is
     not null-extended. (1) Only this block's from rows ([mine]), never a row of an enclosing scope (a correlated
     outer row included): it may not exist where this block reads. (2) Never a null-extended row ([st.nullext]): it
     exists only where it matched. Each partner exists in every combination of rows the block reads, so the ground
     owner axiom of a via row joined here holds inside a derived body as at statement level. (3) The FK owner axiom
     keeps its existence guard ([ground]); (4) the epochs are unchanged: only hypotheses are added.
     (1) and (2) are conservative restrictions: texts they refuse inside a block prove when written at
     statement level, where a row's existence literal is true *)
  let partners = List.filter (fun (r : row) -> not (List.mem_assoc r.rid st.nullext)) !mine in
  List.iter (fun r -> read_obligation st ~selfs ~partners ~hyps:(st.path @ saved_outer @ [ facts ]) ~oj ~span:q.qspan r) !mine;
  (facts, List.rev !items, List.rev !assigns)

(* ---------- owners and principals ---------- *)

and tenant_col st t = List.find_map (fun (c : I.clause) -> match c.c with I.Tenant (t', col) when lc t' = t -> Some (lc col) | _ -> None) st.env.policy.clauses
and vias st t = List.concat_map (fun (c : I.clause) -> match c.c with I.Owned (t', l) when lc t' = t -> List.map (fun (a, b) -> (lc a, lc b)) l | _ -> []) st.env.policy.clauses

(* a null-extended row's rows decide which null-extended row survives, so
   its read is proved in one of two ways only: (a) from its own join's on, the other sources' facts and the where's
   conjuncts that read none of its columns, matched; or (b) the where (with every other fact) is false for the
   null-extended row (each column NULL): the hypotheses give the match, then the read as an inner
   join. Without an own fact (a right or full join, refused) only (b) *)
and read_obligation st ~selfs ?(partners = []) ~hyps ~oj ~span r =
  let owned () = owned_row st ~selfs ~write:false r in
  let hyps = hyps @ List.filter_map (fun (p : row) -> if p.rid = r.rid then None else Some p.db) partners in
  let hyps, goal, alt =
    match List.assoc_opt r.rid st.nullext with
    | None -> (hyps @ [ r.db ], owned, None)
    | Some m ->
        let b_hyps = hyps @ [ r.db ] and b_goal () = conj [ m; owned () ] in
        if List.exists (fun (_, _, o) -> o = Some r.rid) oj.ofacts then
          let keep =
            List.filter_map (fun (f, t, o) -> if o = Some r.rid || not (List.mem r.rid t) then Some f else None) oj.ofacts
            @ List.filter_map (fun (l, t) -> if List.mem r.rid t then None else Some l) oj.leaves
          in
          (* an enclosing where being walked holds this block's truth (an exists in it): it would give back the
             conjuncts (a) drops, so (a) leaves it out *)
          let base = List.filter (fun h -> not (List.mem h st.wheres)) oj.base in
          (base @ keep @ [ m; r.db ], owned, Some (b_hyps, b_goal))
        else (b_hyps, b_goal, None)
  in
  if reads_checked st.env && List.mem r.table (policy_tables st.env) then
    let g = global_cols st.env r.table in
    if g = [] || not (List.for_all (fun (c, _) -> List.mem c g) r.cols) then
      st.obligations <-
        { origin = Printf.sprintf "tenant %s (read, line %d)" r.table (line_of st.env (fst span)); ospan = span; hyps; otable = r.table; goal; alt }
        :: st.obligations

(* the owner of an owned table's row through FK [fk] to [rt]: own_rt(fk), with ground axioms at render time *)
and own_via st r (fk, rt) =
  match row_col st.env r fk with
  | Some v -> Some { v with x = Printf.sprintf "(%s %s)" (own_of_row st.env r rt) v.x }
  | None -> None

and owner_vals st ~write r =
  match tenant_col st r.table with
  | Some c -> ( match row_col st.env r c with Some v -> [ v ] | None -> [])
  | None -> ignore write; List.filter_map (own_via st r) (vias st r.table)

and owned_row st ?(selfs = []) ~write r =
  match owner_vals st ~write r with
  | [] -> "false"
  | vs -> (if write then conj else disj) (List.map (owned_val st ~selfs) vs)

(* a row being read exists: it is its own witness ("the row is its own witness") *)
and login_rows ?(selfs = []) st =
  match login st.env with
  | Some (t, _, _, _) ->
      List.map (fun (r, ex) -> (r, if List.memq r selfs then "true" else ex)) (List.filter (fun (r, _) -> r.table = t && not (List.mem r.rid st.env.nowit)) st.env.rows)
  | None -> []

and holds st r (col, (rhs : v)) =
  match row_col st.env r col with Some v -> (cmp_b st "=" v rhs).t | None -> "false"

and auth st r =
  match login st.env with
  | Some (_, _, matches, requires) ->
      conj
        (List.map (fun (c, p) -> let v = row_col st.env r c in holds st r (c, param_of_sort st p (match v with Some v -> v.sort | None -> "Int"))) matches
        @ List.map (fun (c, l) -> holds st r (c, match l with I.Int n -> { n = "false"; x = num_lit (string_of_int n); sort = "Int" } | I.Str s -> { n = "false"; x = str_lit st.env s; sort = "Str" })) requires)
  | None -> "false"

and staff ?(selfs = []) st =
  match staff_clause st.env with
  | Some (matches, _) ->
      disj
        (List.map
           (fun (r, ex) -> conj (ex :: auth st r :: List.map (fun (c, p) -> let v = row_col st.env r c in holds st r (c, param_of_sort st p (match v with Some v -> v.sort | None -> "Str"))) matches))
           (login_rows ~selfs st))
  | None -> "false"

and owned_val st ?(selfs = []) (v : v) =
  let pcol = match login st.env with Some (_, p, _, _) -> p | None -> "" in
  let params = List.filter_map (fun (c : I.clause) -> match c.c with I.Principal_param { param; _ } -> Some param | _ -> None) st.env.policy.clauses in
  conj
    [ neg v.n;
      disj
        (staff ~selfs st
        :: List.map (fun (r, ex) -> match row_col st.env r pcol with Some p -> conj [ ex; auth st r; neg p.n; Printf.sprintf "(= %s %s)" v.x p.x ] | None -> "false") (login_rows ~selfs st)
        @ List.map (fun p -> let pv = param st p in conj [ neg pv.n; Printf.sprintf "(= %s %s)" v.x pv.x ]) params) ]

(* ---------- statements and write obligations ---------- *)

let line st (sp : span) = line_of st.env (fst sp)

let oblige st ~origin ~span ~table ~hyps goal = st.obligations <- { origin; ospan = span; hyps; otable = table; goal; alt = None } :: st.obligations

(* the login table's match columns: those the login clause and the staff clause compare with a
   param. Staff is whoever holds a row whose staff match column equals the staff address and knows that row's
   credentials; the proof says nothing about who may create or rename such a row, so a write naming one of these
   columns of the login table is refused wherever it is reachable (since no escape admits it: under (sql-unchecked access ..) it is refused live) *)
let match_cols_of = I.match_cols
let match_cols env = match_cols_of env.policy

let match_write st ~span ~what t c =
  match match_cols st.env with
  | Some (lt, cols) when lc t = lt && List.mem (lc c) cols ->
      (* under an access escape the obligation below is waived; the write is refused live *)
      if st.env.escape then
        refuse_live st.env span (Printf.sprintf "`%s.%s` (line %d): a write to a login match column (%s)" lt (lc c) (line st span) what);
      oblige st ~span ~table:lt ~hyps:st.path
        ~origin:(Printf.sprintf "match-column %s %s.%s (line %d)" what lt (lc c) (line st span))
        (fun () -> "false")
  | _ -> ()

let unproved_marker = "%unproved:"

(* a write target: an alias of the from clause, else a fresh row of the table *)
let target_row st name from =
  let name = lc name in
  let saved = st.scope in
  st.scope <- [] :: st.scope;
  let push b = match st.scope with blk :: rest -> st.scope <- (b :: blk) :: rest | [] -> () in
  (* the outer joins as in a select: a null-extended target is written only where it matched *)
  let fl, rows = from_clause st ~ex:"true" push from in
  let facts = ref (List.rev_map (fun (f, _, _) -> f) fl) in
  let r =
    match List.assoc_opt name (List.hd st.scope) with
    | Some r -> r
    | None ->
        let t = table_name st name in
        let r = new_row st.env ~table:t ~label:t "true" in
        push (t, r);
        r
  in
  (r, facts, fl, saved, List.filter (fun (r' : row) -> r'.rid <> r.rid) rows)

(* every other row of an update's or delete's from clause is read, as in a select *)
let from_reads st ~span ~hyps ~oj others =
  let selfs = List.filter (fun (r : row) -> not (List.mem_assoc r.rid st.nullext)) others in
  List.iter (fun r -> read_obligation st ~selfs ~hyps ~oj ~span r) others

(* (link T): a declared relaxation of an owned link table *)
let is_link st t = List.exists (fun (c : I.clause) -> match c.c with I.Link t' -> lc t' = t | _ -> false) st.env.policy.clauses
let is_same st t = is_link st t || List.exists (fun (c : I.clause) -> match c.c with I.Same_tenant t' -> lc t' = t | _ -> false) st.env.policy.clauses

(* (same-tenant T) and (link T) ask the via owners of a new or re-pointed row equal (provable only with
   a unique key on the login match); never an axiom over the rows already there *)
let same_tenant st ~what ~span ~hyps t owners =
  match owners with
  | o1 :: (_ :: _ as rest) when is_same st t ->
      oblige st ~origin:(Printf.sprintf "same-tenant %s (%s, line %d)" t what (line st span)) ~span ~table:t ~hyps (fun () -> conj (List.map (fun o -> Printf.sprintf "(= %s %s)" o1 o) rest))
  | _ -> ()

let write_obligation st ~what ~span r facts where =
  let leaves = ref [] in
  let w = match where with Some e -> (eb ~leaf:(fun b t -> leaves := (b.t, t) :: !leaves) st e).t | None -> "true" in
  let m = match List.assoc_opt r.rid st.nullext with Some m -> [ m ] | None -> [] in
  let hyps = st.path @ List.rev !facts @ [ w ] @ m in
  (* a write needs every via owned, a read one; a delete of a (link T) row one *)
  let write = not (what = "delete" && is_link st r.table) in
  if List.mem r.table (policy_tables st.env) then
    oblige st ~origin:(Printf.sprintf "tenant %s (%s, line %d)" r.table what (line st span)) ~span ~table:r.table ~hyps (fun () -> owned_row st ~write r);
  (hyps, !leaves)

(* the new owner of a set or inserted value: a principal (tenant column), or owned through each via *)
let new_owner st ~what ~span ~hyps t col (v : v) =
  (if List.mem t (policy_tables st.env) then
    let goal =
      if tenant_col st t = Some col then Some (fun () -> owned_val st v)
      else
        (* the owner function of this program point, not of the end of the walk *)
        match List.assoc_opt col (vias st t) with Some rt -> let own = own_now st.env rt in Some (fun () -> owned_val st { v with x = Printf.sprintf "(%s %s)" own v.x }) | None -> None
    in
    Option.iter (fun g -> oblige st ~origin:(Printf.sprintf "tenant %s (%s %s, line %d)" t what col (line st span)) ~span ~table:t ~hyps g) goal);
  (* (ref T C TARGET): a written value is NULL or the key of a TARGET row the principal owns *)
  List.iter
    (fun (c : I.clause) ->
      match c.c with
      | I.Ref { table; column; target } when lc table = t && lc column = col ->
          let own = own_now st.env (lc target) in
          oblige st ~origin:(Printf.sprintf "ref %s.%s (%s, line %d)" t col what (line st span)) ~span ~table:t ~hyps (fun () ->
              disj [ v.n; owned_val st { v with x = Printf.sprintf "(%s %s)" own v.x } ])
      | _ -> ())
    st.env.policy.clauses

(* an update of a via column of a (link T) row: the new via values, the old ones elsewhere, owners equal *)
let link_update st ~span ~hyps r sets =
  let vs = vias st r.table in
  if is_link st r.table && List.exists (fun (c, _) -> List.mem_assoc c vs) sets then
    same_tenant st ~what:"update" ~span ~hyps r.table
      (List.filter_map (fun (fk, rt) -> Option.map (fun (v : v) -> Printf.sprintf "(%s %s)" (own_now st.env rt) v.x) (match List.assoc_opt fk sets with Some v -> Some v | None -> row_col st.env r fk)) vs)

let insert_cols st t cols =
  match cols with
  | Some l -> List.map lc l
  | None -> (
      (* no column list: the snapshot's column order, identity columns skipped *)
      match Sc.find_table st.env.schema t with
      | Some tb ->
          (* a rowversion column (the snapshot's type `timestamp`/`rowversion`) is skipped by SQL
             Server too: the order is not the snapshot's, so refused. Computed columns, which SQL Server
             skips as well, are not in the snapshot *)
          if List.exists (fun (c : Sc.column) -> List.mem (lc c.ctype) [ "timestamp"; "rowversion" ]) tb.columns then
            refuse st.env st.cur (Printf.sprintf "insert into `%s` with no column list (line %d): a rowversion column" t (line_of st.env (fst st.cur)));
          List.filter_map (fun (c : Sc.column) -> if c.identity then None else Some (lc c.cname)) tb.columns
      | None -> [])

let bind st l v = let n = lc (strip_at l) in st.locals <- (n, share st ("l_" ^ n) v) :: st.locals

(* a value assigned to a declared local takes the local's type *)
let to_decl st l (v : v) = match List.assoc_opt (lc (strip_at l)) st.dtypes with Some ty -> coerce st ty v | None -> v

(* a local both sides agree on stays; else an ite on the condition *)
let merge_locals st c (a : (string * v) list) (b : (string * v) list) =
  let names = List.sort_uniq compare (List.map fst a @ List.map fst b) in
  st.locals <-
    List.filter_map
      (fun n ->
        match List.assoc_opt n a, List.assoc_opt n b with
        | Some x, Some y when x = y -> Some (n, x)
        | Some x, Some y when x.sort = y.sort -> let v = { n = ite c x.n y.n; x = ite c x.x y.x; sort = x.sort } in join_width st.env v.x [ x.x; y.x ]; Some (n, share st ("m_" ^ n) v)
        | Some x, _ | _, Some x -> Some (n, fresh_v st ~uninterp:false ("m_" ^ n) x.sort)
        | None, None -> None)
      names

(* a write to [t] ("*": any): a later row of it is no key-equal of an earlier one *)
let wrote st t = st.env.writes <- t :: st.env.writes

(* names a statement may have assigned, locals and request or procedure params alike: each becomes a fresh local
   (a param is read through its local from here on; the request value stays what auth and owned() compare) *)
let forget st names =
  let sort n = match List.assoc_opt n st.locals, List.assoc_opt n st.params with Some v, _ | None, Some v -> v.sort | None, None -> "Int" in
  List.iter (fun n -> bind st n (fresh_v st ~uninterp:false ("u_" ^ n) (sort n))) (List.sort_uniq compare names)

(* every name a dropped statement may assign: all locals and all params (a sort-keyed param copy is the same name) *)
let all_names st = List.map fst st.locals @ List.filter (fun n -> not (String.contains n '%')) (List.map fst st.params)

(* an assignment that fails (overflow, conversion, a subquery of two rows) leaves its target as it was
   and the batch goes on (xact_abort off): the new value or the old one *)
let may_fail st l (prev : v) (e : P.e) (v : v) =
  let null_lit =
    match e.e with
    | P.Null -> true
    | P.Col _ | P.Prm _ | P.Sysv _ | P.Lit _ | P.Star _ | P.Bin _ | P.Not _ | P.And _ | P.Or _ | P.Is_null _ | P.In _ | P.In_q _ | P.Exists _ | P.Like _
    | P.Between _ | P.Call _ | P.Case _ | P.Cast _ | P.Sub _ ->
        false
  in
  if null_lit then v
  else if prev.sort <> v.sort then fresh_v st ~uninterp:false ("a_" ^ strip_at l) v.sort
  else
      let ok = const st.env "ok" "Bool" in
      let r = { n = ite ok v.n prev.n; x = ite ok v.x prev.x; sort = v.sort } in
      join_width st.env r.x [ v.x; prev.x ];
      r

(* a write to a table whose snapshot records a trigger: the trigger's own reads and writes are unseen *)
let triggered st t =
  match Sc.find_table st.env.schema t with
  | Some tb when tb.triggers <> [] ->
      refuse st.env st.cur (Printf.sprintf "a write to `%s` (line %d): its trigger `%s` is not checked" t (line st st.cur) (List.hd tb.triggers))
  | _ -> ()

let pair_eq (a : v) (b : v) = conj [ Printf.sprintf "(= %s %s)" a.n b.n; disj [ a.n; Printf.sprintf "(= %s %s)" a.x b.x ] ]
let key_eq (a : v) (b : v) = conj [ neg a.n; neg b.n; Printf.sprintf "(= %s %s)" a.x b.x ]

(* ---------- procedure contracts ---------- *)

let proc_name n = let n = lc n in if String.length n > 4 && String.sub n 0 4 = "dbo." then String.sub n 4 (String.length n - 4) else n
let contract env name = List.find_map (fun (c : I.clause) -> match c.c with I.Procedure p when p.pname = proc_name name -> Some p | _ -> None) env.policy.clauses

let rec pred_owns acc = function
  | I.And l | I.Or l -> List.fold_left pred_owns acc l
  | I.Not q -> pred_owns acc q
  | I.Owns (t, _) -> lc t :: acc
  | I.Cmp _ | I.Is_null _ | I.Principal _ | I.Staff -> acc

(* every table an owner function is made for: the via targets and the contracts' owns tables *)
let owner_tables env =
  List.sort_uniq compare
    (List.concat_map (fun (c : I.clause) -> match c.c with I.Owned (_, l) -> List.map (fun (_, rt) -> lc rt) l | I.Ref { target; _ } -> [ lc target ] | I.Procedure p -> pred_owns [] (Option.value p.requires ~default:(I.And [])) | _ -> []) env.policy.clauses)

(* the params that name the principal (login and staff matches, principal params): a contracted exec passes each
   formal of them the request's own value, so that the body's principals are the caller's *)
let identity_params_of (policy : I.t) =
  List.sort_uniq compare
    (List.concat_map
       (fun (c : I.clause) ->
         match c.c with
         | I.Login { matches; _ } | I.Staff_clause { matches; _ } -> List.map (fun (_, p) -> "@" ^ lc (strip_at p)) matches
         | I.Principal_param { param; _ } -> [ "@" ^ lc (strip_at param) ]
         | _ -> [])
       policy.clauses)

let identity_params env = identity_params_of env.policy

(* the body text of a contract: its one create procedure, else why not *)
let contract_body env (pr : I.proc) =
  match pr.body with
  | None -> Error "trusted"
  | Some f -> (
      match env.body_text f with
      | None -> Error (Printf.sprintf "no body text %s" (Filename.basename f))
      | Some src -> (
          match List.filter (fun (s : P.st) -> not (is_empty_block s)) (P.parse P.Mssql src) with
          (* a body with no begin runs to the end of the file, so a second create with no go
             before it parses as a statement of the first body; SQL Server refuses a create that is not the first
             statement of its batch, and the file is not one create procedure *)
          | [ { st = P.Proc (n, formals, b); _ } ] when not (has_proc b) -> Ok (src, proc_name n, formals, b)
          | _ -> Error (Printf.sprintf "%s is not one create procedure" (Filename.basename f))))

let contract_formals env (pr : I.proc) =
  match pr.params, contract_body env pr with
  | Some l, _ -> Some l
  | None, Ok (_, _, fs, _) -> Some (List.map (fun (p, _, _) -> "@" ^ p) fs)
  | None, Error _ -> None

let lit_v st = function I.Int n -> { n = "false"; x = num_lit (string_of_int n); sort = "Int" } | I.Str s -> { n = "false"; x = str_lit st.env s; sort = "Str" }

(* a contract predicate, two-valued (a comparison with NULL is false), read alike at the call and in the body *)
let rec pred_t st ~term ~owns ~principal ~staffp (p : I.pred) =
  let go = pred_t st ~term ~owns ~principal ~staffp in
  let tv ?sort = function I.Lit l -> lit_v st l | I.Param f -> term sort f in
  let sort_of = function I.Lit l -> Some (lit_v st l).sort | I.Param _ -> None in
  match p with
  | I.And l -> conj (List.map go l)
  | I.Or l -> disj (List.map go l)
  | I.Not q -> neg (go q)
  | I.Cmp (o, a, b) -> (cmp_b st o (tv ?sort:(sort_of b) a) (tv ?sort:(sort_of a) b)).t
  | I.Is_null t -> (tv t).n
  | I.Owns (t, x) -> owns (lc t) (tv x)
  | I.Principal x -> principal (tv x)
  | I.Staff -> staffp ()

let staff_w st w =
  match staff_clause st.env with
  | Some (matches, _) -> conj (List.map (fun (c, p) -> let v = row_col st.env w c in holds st w (c, param_of_sort st p (match v with Some v -> v.sort | None -> "Str"))) matches)
  | None -> "false"

(* in the body: a requires atom names a principal through a fresh login row of its own, which exists where the atom
   is assumed (a skolem of the caller's witness) *)
let witness_label = "principal (the contract's requires)"

let witness st k =
  match login st.env with
  | None -> "false"
  | Some (lt, pcol, _, _) -> (
      let pre = const st.env "pre" "Bool" in
      let w = new_row st.env ~table:lt ~label:witness_label pre in
      match row_col st.env w pcol with Some p -> conj [ pre; auth st w; k w p ] | None -> "false")

let assumed_owner st (v : v) =
  let params = List.filter_map (fun (c : I.clause) -> match c.c with I.Principal_param { param; _ } -> Some param | _ -> None) st.env.policy.clauses in
  (* as a caller proves it (owned_val): the value is not NULL on every path, the staff one included *)
  witness st (fun w p ->
      conj
        [ neg v.n;
          disj
            (staff_w st w :: conj [ neg p.n; Printf.sprintf "(= %s %s)" v.x p.x ]
            :: List.map (fun pp -> let pv = param st pp in conj [ neg pv.n; Printf.sprintf "(= %s %s)" v.x pv.x ]) params) ])

let body_hyp st (p : I.pred) =
  pred_t st ~term:(fun sort f -> match sort with Some s -> param_of_sort st f s | None -> param st f)
    ~owns:(fun t v -> if v.sort <> "Int" then "false" else assumed_owner st { v with x = Printf.sprintf "(%s %s)" (own_now st.env t) v.x })
    ~principal:(assumed_owner st)
    ~staffp:(fun () -> witness st (fun w _ -> staff_w st w))
    p

(* a contracted exec: the caller proves requires over the arguments, each identity formal gets the request's
   value; the effects are the contract's: its writes, @rc and the output arguments forgotten *)
let exec_contract st ~span rc (pr : I.proc) args =
  let l = line st span in
  let formals = contract_formals st.env pr in
  let bad = ref [] in
  let bound =
    List.mapi
      (fun i (f, (v : v), out, (e : P.e)) ->
        let f = match f, formals with Some f, _ -> Some ("@" ^ f) | None, Some fs -> List.nth_opt fs i | None, None -> None in
        (match f, formals with
         | Some f, Some fs when not (List.mem f fs) -> bad := Printf.sprintf "no formal %s" f :: !bad
         | None, _ -> bad := Printf.sprintf "argument %d has no formal" (i + 1) :: !bad
         | _ -> ());
        (f, v, out, e))
      args
  in
  (* a placeholder passed to a formal of the body's declared type: one family *)
  (match contract_body st.env pr with
   | Ok (_, _, fs, _) ->
       List.iter
         (fun (f, (v : v), _, _) ->
           match f, List.assoc_opt v.x st.env.tyof with
           | Some f, Some (true, pl, pt) -> (
               match List.find_opt (fun (p, _, _) -> "@" ^ lc (strip_at p) = lc f) fs with
               | Some (_, ty, _) ->
                   let ft = lc (String.trim (List.hd (String.split_on_char '(' ty))) in
                   if family ft <> family pt then refuse st.env span (Printf.sprintf "`%s` (exec, line %d) is `%s`, the formal %s is `%s`: an argument of two type families is not checked" pl l pt f ft)
               | None -> ())
           | _ -> ())
         bound
   | Error _ -> ());
  (* an argument the formal's declared type may change (a string cut to its length, a decimal
     rounded) is a fresh value in the contract, as a declare's coerce makes it; a caller's identity is then not the
     body's. The caller's type: a placeholder's declared one, an integer's, else not known *)
  let ftys = match contract_body st.env pr with Ok (_, _, fs, _) -> List.map (fun (p, ty, _) -> ("@" ^ lc (strip_at p), ty)) fs | Error _ -> [] in
  let src_of (v : v) =
    match List.assoc_opt v.x st.env.tyof with
    | Some (true, pl, _) -> List.assoc_opt (lc (strip_at pl)) st.env.pfull
    | Some (false, _, ty) when family ty = "integer" -> Some ty
    | Some _ | None -> None
  in
  (* a value of no known type (an untyped text's param takes its sort from the context): an Int into an integer
     formal, anything into nvarchar(max) *)
  let keeps (v : v) ty = match src_of v with None when v.sort = "Int" && family (fst (type_parts ty)) = "integer" -> true | src -> lossless ~src ~dst:ty in
  let bound =
    List.map
      (fun (f, (v : v), out, e) ->
        match Option.bind f (fun f -> List.assoc_opt (lc f) ftys) with
        | Some ty when not (keeps v ty) ->
            (f, { (value st.env ~label:(Printf.sprintf "%s as the formal's `%s` holds it" (Option.get f) ty) ~nullable:true "cut" v.sort) with n = v.n }, out, e)
        | _ -> (f, v, out, e))
      bound
  in
  let arg f = List.find_map (fun (g, v, _, _) -> if g = Some f then Some v else None) bound in
  let owns_at = List.map (fun t -> (t, own_now st.env t)) (owner_tables st.env) in
  let req = Option.value pr.requires ~default:(I.And []) in
  (* a formal the call leaves out has its default, which the caller does not see: any value *)
  let unbound = List.map (fun f -> (f, fresh_v st ~uninterp:false ("dflt_" ^ strip_at f) "Int")) (Option.value formals ~default:[]) in
  let term _ f = match arg f with Some v -> v | None -> ( match List.assoc_opt f unbound with Some v -> v | None -> fresh_v st ~uninterp:false "dflt" "Int") in
  let ids = List.filter (fun p -> match formals with Some fs -> List.mem p fs | None -> true) (identity_params st.env) in
  let id_eqs = List.map (fun p -> match arg p with Some v -> pair_eq v (param_of_sort st p v.sort) | None -> "false") ids in
  (match !bad with
   | m :: _ -> oblige st ~origin:(Printf.sprintf "%scontract %s (exec, line %d): %s" unproved_marker pr.pname l m) ~span ~table:"" ~hyps:st.path (fun () -> "false")
   | [] ->
       oblige st ~origin:(Printf.sprintf "contract %s (exec, line %d)" pr.pname l) ~span ~table:"" ~hyps:st.path (fun () ->
           conj
             (id_eqs
             @ [ pred_t st ~term
                   ~owns:(fun t v -> if v.sort <> "Int" then "false" else owned_val st { v with x = Printf.sprintf "(%s %s)" (Option.value (List.assoc_opt t owns_at) ~default:(own_now st.env t)) v.x })
                   ~principal:(fun v -> owned_val st v) ~staffp:(fun () -> staff st) req ])));
  let outs = List.filter_map (fun (f, _, out, (e : P.e)) -> match prm_of e with Some p when out || (match f with Some f -> List.mem f pr.outputs | None -> true) -> Some (lc (strip_at p)) | Some _ | None -> None) bound in
  forget st (Option.to_list (Option.map strip_at rc) @ outs);
  (* a contract's tables are classified like the text's own *)
  List.iter (fun t -> if not (classified st.env t) then refuse st.env span (Printf.sprintf "contract %s (line %d): `%s` has no tenant, owned or global clause" pr.pname l t)) (pr.preads @ pr.pwrites);
  List.iter (fun t -> triggered st t; wrote st t) pr.pwrites;
  st.env.creads <- pr.preads @ st.env.creads;
  if not (List.mem pr.pname st.env.called) then st.env.called <- st.env.called @ [ pr.pname ]

(* a procedure's formal: a param of its declared type, an integer of its declared width *)
let formal st (p, ty, _) =
  let base = List.hd (String.split_on_char '(' ty) in
  let v = param_of_sort st p (sort_of_type base) in
  Option.iter (note_width st.env v.x) (int_rank base)

(* under an access escape, a write's output clause: its into table is in the snapshot, and no login match column
   (or star) is output from a statement on the login table; outside an escape nothing (the allowlist refuses into) *)
let local_name n = String.length n > 0 && (n.[0] = '@' || n.[0] = '#')

let rec out_cols (e : P.e) =
  match e.e with
  | P.Col (_, c) -> [ lc c ]
  | P.Star _ -> [ "*" ]
  | P.Bin (_, a, b) | P.And (a, b) | P.Or (a, b) | P.Like (a, b, _) -> out_cols a @ out_cols b
  | P.Not a | P.Is_null (a, _) | P.Cast (a, _) | P.In_q (a, _, _) -> out_cols a
  | P.Between (a, b, c) -> out_cols a @ out_cols b @ out_cols c
  | P.In (a, l, _) -> List.concat_map out_cols (a :: l)
  | P.Call (_, l) -> List.concat_map out_cols l
  | P.Case (s, arms, el) -> List.concat_map out_cols (Option.to_list s @ List.concat_map (fun (a, b) -> [ a; b ]) arms @ Option.to_list el)
  | P.Prm _ | P.Sysv _ | P.Lit _ | P.Null | P.Sub _ | P.Exists _ -> []

and escape_output st t from (o : P.output option) =
  match o with
  | None -> ()
  | Some o -> (
      (match o.into with
       | Some i when not (local_name i) -> (
           let it = table_name st i in
           (* each into column is a column of the into table; an into column is written,
              so a login match column there is refused as by a set (match_write), every column when there is no list *)
           match Sc.find_table st.env.schema it with
           | Some tb ->
               let cols = match o.into_cols with Some l -> List.map lc l | None -> List.map (fun (c : Sc.column) -> lc c.cname) tb.columns in
               let l = line_of st.env (fst st.cur) in
               List.iter (fun c -> if Sc.column tb c = None then refuse_live st.env st.cur (Printf.sprintf "`%s` (line %d): no column `%s` in `%s`" c l c it)) cols;
               List.iter (match_write st ~span:st.cur ~what:"output into" it) cols
           | None -> ())
       | Some _ | None -> ());
      match login_table st with
      | Some (lt, cols) ->
          let base n = let n = lc n in if String.length n > 4 && String.sub n 0 4 = "dbo." then String.sub n 4 (String.length n - 4) else n in
          let srcs = match from with Some (s, js) -> List.filter_map (function P.Tbl (n, _) -> Some (base n) | _ -> None) (s :: List.map (fun (j : P.join) -> j.src) js) | None -> [] in
          if List.mem lt (base t :: srcs) then
            List.iter
              (fun c ->
                if c = "*" || List.mem c cols then
                  refuse_live st.env st.cur (Printf.sprintf "`%s` (line %d): a login match column in an output clause" c (line_of st.env (fst st.cur))))
              (List.sort_uniq compare (List.concat_map out_cols o.cols))
      | None -> ())

(* under an access escape the contract obligations are waived, so an exec stands only on a
   contracted 1-part (or dbo.) procedure; sp_executesql runs any text and is refused whatever its qualification (no
   policy may contract it). The string forms (`exec (@s)`, `execute ('..')`) are already unparsed, refused live *)
let escape_exec st name =
  let n = lc name in
  let last = match String.rindex_opt n '.' with Some i -> String.sub n (i + 1) (String.length n - i - 1) | None -> n in
  let l = line_of st.env (fst st.cur) in
  let why =
    if last = "sp_executesql" then Some "dynamic SQL is not checked"
    else if String.contains (proc_name n) '.' then Some "a procedure name of more than dbo. and one part is not checked"
    else if contract st.env n = None then Some "a procedure with no contract is not checked"
    else None
  in
  Option.iter (fun w -> refuse_live st.env st.cur (Printf.sprintf "`exec %s` (line %d): %s" n l w)) why

(* under an access escape an output clause's items are walked as select-list items, `inserted`
   and `deleted` bound to the target table beside the statement's own sources: the snapshot and the login column rule
   apply to them as to a select (a subquery included) *)
let escape_output_items st ~ins ~del table (o : P.output option) =
  match o with
  | Some o when st.env.escape ->
      let pseudo = (if ins then [ ("inserted", new_row st.env ~table ~label:"inserted" "true") ] else []) @ if del then [ ("deleted", new_row st.env ~table ~label:"deleted" "true") ] else [] in
      let saved = st.scope in
      st.scope <- (match st.scope with blk :: rest -> (pseudo @ blk) :: rest | [] -> [ pseudo ]);
      Fun.protect ~finally:(fun () -> st.scope <- saved) (fun () ->
          List.iter (fun e -> ignore (ev st (match alias_item e with Some (_, v) -> v | None -> e))) o.cols)
  | Some _ | None -> ()

let rec walk st (s : P.st) =
  (* under an access escape every statement is walked, after a return or throw too *)
  if (not st.ended) || st.env.escape then (
    st.cur <- s.sspan;
    if st.env.escape then (
      match s.st with
      | P.Insert (t, _, _, o) -> escape_output st t None o
      | P.Update (t, _, from, _, o) | P.Delete (t, from, _, o) -> escape_output st t from o
      | P.Exec (_, name, _) -> escape_exec st name
      | _ -> ());
    match s.st with
    | P.Declare l ->
        List.iter
          (fun (n, ty, e) ->
            let null = nul st.env (sort_of_type (List.hd (String.split_on_char '(' ty))) in
            st.dtypes <- (lc (strip_at n), ty) :: st.dtypes;
            bind st n (match e with Some e -> may_fail st n null e (coerce st ty (ev st ~sort:null.sort e)) | None -> null))
          l
    | P.Declare_table (n, cols) -> st.env.tvars <- (lc n, cols) :: st.env.tvars
    | P.Set_option _ | P.Tx _ -> ()
    | P.Set (l, e) ->
        let prev = local st l in
        let v = ev st ?sort:(Option.map (fun (v : v) -> v.sort) prev) e in
        (* no local yet: a request or procedure param keeps its value when the set fails *)
        let v = to_decl st l v in
        bind st l (may_fail st l (match prev with Some p -> p | None -> param_of_sort st l v.sort) e v)
    | P.Select q when List.exists is_assign q.items ->
        (* no row leaves every target as it was (a request or procedure param: the caller's value,
           a local: its prior value); some rows: one matching row's values (the last). A target the select itself
           reads (select @a = @a + x, a where on @a) is assigned row after row: any value *)
        let has, _, assigns = existence st ~base:"has" q in
        let text = let i, j = q.qspan in lc (String.sub st.env.src i (max 0 (min (String.length st.env.src) j - i))) in
        let targets = List.filter_map (function P.Assign (l, _) -> Some (lc (strip_at l)) | P.Expr _ -> None) q.items in
        let uses n =
          let k = "@" ^ n and len = String.length text in
          let id c = (c >= 'a' && c <= 'z') || (c >= '0' && c <= '9') || c = '_' || c = '@' || c = '#' || c = '$' in
          let rec go i acc = if i + String.length k > len then acc else if String.sub text i (String.length k) = k && (i = 0 || not (id text.[i - 1])) && (i + String.length k = len || not (id text.[i + String.length k])) then go (i + 1) (acc + 1) else go (i + 1) acc in
          go 0 0
        in
        let self_ref = List.exists (fun n -> uses n > List.length (List.filter (( = ) n) targets)) targets in
        List.iter (fun (l, (v : v)) ->
            let v = to_decl st l v in
            let v = if self_ref then fresh_v st ~uninterp:false ("acc_" ^ l) v.sort else v in
            let prev = match local st l with Some p -> p | None -> param_of_sort st l v.sort in
            (* an item that fails (a conversion into the target, an overflow) assigns no target and
               the batch goes on (xact_abort off): each target is also its prior value under a literal of its own *)
            let ok = const st.env "ok" "Bool" in
            let has = conj [ has; ok ] in
            bind st l (if prev.sort = v.sort then (let r = { n = ite has v.n prev.n; x = ite has v.x prev.x; sort = v.sort } in join_width st.env r.x [ v.x; prev.x ]; r) else fresh_v st ~uninterp:false ("a_" ^ l) v.sort)) assigns
    | P.Select q -> ignore (block st ~ex:"true" q)
    | P.Update (t, sets, from, where, o) ->
        let r, facts, fl, saved, others = target_row st t from in
        st.env.nowit <- r.rid :: st.env.nowit;
        triggered st r.table;
        let path = st.path in
        let hyps, leaves = write_obligation st ~what:"update" ~span:s.sspan r facts where in
        (* set s.c = ..: the column c; set @v = ..: a local assigned from some updated row *)
        let col c = match String.rindex_opt c '.' with Some i -> String.sub c (i + 1) (String.length c - i - 1) | None -> c in
        (* a set column the target's table lacks is refused (it would get no new-owner obligation) *)
        List.iter (fun (c, _) -> if c.[0] <> '@' && known_has st r (lc (col c)) = Some false then no_col st r None (lc (col c))) sets;
        List.iter (fun (c, _) -> if c.[0] <> '@' then match_write st ~span:s.sspan ~what:"update" r.table (col c)) sets;
        let vals = List.map (fun (c, e) -> (lc c, ev st e)) sets in
        (* after the set list, so the global-read test sees every column it reads *)
        from_reads st ~span:s.sspan ~hyps ~oj:{ base = path; ofacts = fl; leaves } others;
        List.iter (fun (c, v) -> if c.[0] <> '@' then Option.iter (fun cv -> meet_types st ~what:"set" cv v) (row_col st.env r (lc (col c)))) vals;
        List.iter (fun (c, v) -> if c.[0] <> '@' then new_owner st ~what:"set" ~span:s.sspan ~hyps r.table (col c) v) vals;
        link_update st ~span:s.sspan ~hyps r (List.filter_map (fun (c, v) -> if c.[0] = '@' then None else Some (col c, v)) vals);
        forget st (List.filter_map (fun (c, _) -> if c.[0] = '@' then Some (strip_at c) else None) vals);
        wrote st r.table;
        escape_output_items st ~ins:true ~del:true r.table o;
        st.scope <- saved
    | P.Delete (t, from, where, o) ->
        let r, facts, fl, saved, others = target_row st t from in
        st.env.nowit <- r.rid :: st.env.nowit;
        triggered st r.table;
        let path = st.path in
        let hyps, leaves = write_obligation st ~what:"delete" ~span:s.sspan r facts where in
        from_reads st ~span:s.sspan ~hyps ~oj:{ base = path; ofacts = fl; leaves } others;
        wrote st r.table;
        escape_output_items st ~ins:false ~del:true r.table o;
        st.scope <- saved
    | P.Insert (t, cols, src, o) ->
        let t = table_name st t in
        insert st ~span:s.sspan t cols src;
        escape_output_items st ~ins:true ~del:false t o
    | P.If (c, a, b) ->
        st.in_if <- true;
        let c = Fun.protect ~finally:(fun () -> st.in_if <- false) (fun () -> eb st c) in
        let path0 = st.path and l0 = st.locals in
        st.path <- path0 @ [ c.t ]; walk st a;
        let ended_a = st.ended and la = st.locals in
        st.ended <- false; st.path <- path0 @ [ neg c.t ]; st.locals <- l0;
        Option.iter (walk st) b;
        let ended_b = st.ended and lb = st.locals in
        st.path <- path0 @ (if ended_a && ended_b then [ "false" ] else if ended_a then [ neg c.t ] else if ended_b then [ c.t ] else []);
        st.ended <- ended_a && ended_b;
        if ended_a then st.locals <- lb else if ended_b then st.locals <- la else merge_locals st c.t la lb
    | P.Block l -> List.iter (walk st) l
    | P.Try (a, b) ->
        (* refused; still walked for its obligations: both bodies, every local forgotten after *)
        List.iter (walk st) a;
        st.ended <- false;
        List.iter (walk st) b;
        st.ended <- false;
        forget st (all_names st)
    | P.Return _ | P.Throw _ -> st.ended <- true
    | P.Exec (rc, name, args) when contract st.env name <> None ->
        let args = List.map (fun (f, e, out) -> (f, ev st e, out, e)) args in
        exec_contract st ~span:s.sspan rc (Option.get (contract st.env name)) args
    | P.Exec (rc, name, args) ->
        List.iter (fun (_, e, _) -> ignore (ev st e)) args;
        (* exec @rc = p @a output: @rc and every param argument may be assigned *)
        forget st (Option.to_list (Option.map strip_at rc) @ List.filter_map (fun (_, (e : P.e), _) -> Option.map (fun p -> lc (strip_at p)) (prm_of e)) args);
        wrote st "*";
        oblige st ~origin:(Printf.sprintf "%s`exec %s`: no procedure contract" unproved_marker name) ~span:s.sspan ~table:"" ~hyps:st.path (fun () -> "false")
    | P.Proc (_, params, body) ->
        List.iter (formal st) params;
        walk st body
    | P.Merge _ | P.Unparsed _ ->
        (* refused by the allowlist; walked on as a statement that may assign any local and write any table *)
        forget st (all_names st); wrote st "*"; st.ident <- fresh_v st ~uninterp:false "ident" "Int")

and insert st ~span t cols src =
  let names = insert_cols st t cols in
  (* a listed column the table lacks is refused *)
  List.iter
    (fun c -> if table_has st t c = Some false then refuse_live st.env st.cur (Printf.sprintf "`%s` (line %d): no column `%s` in `%s`" c (line st span) c t))
    names;
  List.iter (match_write st ~span ~what:"insert" t) names;
  let rows =
    match src with
    | `Values rs ->
        (* a value takes its column's sort, so the inserted row's columns are the values *)
        let sort i = Option.bind (List.nth_opt names i) (fun c -> Option.bind (Sc.find_table st.env.schema t) (fun tb -> Option.map (fun (col : Sc.column) -> sort_of_type col.ctype) (Sc.column tb c))) in
        List.map (fun r -> (st.path, List.mapi (fun i e -> ev st ?sort:(sort i) e) r)) rs
    | `Query q ->
        (* one arbitrary selected row: its conditions are the hypotheses *)
        (* an aggregate inserts its one row whatever rows match: existence, not the where *)
        let has, items, _ = existence st ~base:"ins_has" q in
        [ (st.path @ [ has ], List.map snd items) ]
  in
  let local = String.length t > 0 && (t.[0] = '@' || t.[0] = '#') in
  List.iter
    (fun (hyps, vs) ->
      if List.length vs <> List.length names && List.mem t (policy_tables st.env) then
        oblige st ~origin:(Printf.sprintf "%sinsert %s (line %d): the values do not match the columns" unproved_marker t (line st span)) ~span ~table:t ~hyps (fun () -> "false")
      else if not local then (
        let pairs = List.combine (List.filteri (fun i _ -> i < List.length vs) names) (List.filteri (fun i _ -> i < List.length names) vs) in
        (* an omitted tenant or via column takes its default: the snapshot records none, so NULL (no owner) *)
        let omitted =
          List.filter_map
            (fun c -> if List.mem_assoc c pairs then None else Some (c, nul st.env (match Option.bind (Sc.find_table st.env.schema t) (fun tb -> Sc.column tb c) with Some col -> sort_of_type col.ctype | None -> "Int")))
            (Option.to_list (tenant_col st t) @ List.map fst (vias st t))
        in
        (* a NULL into a NOT NULL column fails this insert, and only this one: its own obligations hold where the
           values are not NULL (never a fact for any other statement) *)
        let hyps =
          hyps
          @ List.filter_map
              (fun (c, (v : v)) -> match Option.bind (Sc.find_table st.env.schema t) (fun tb -> Sc.column tb c) with Some col when not col.null -> Some (neg v.n) | _ -> None)
              pairs
        in
        List.iter (fun (c, v) -> new_owner st ~what:"insert" ~span ~hyps t c v) (pairs @ omitted);
        (* (same-tenant T) asks the via owners equal (provable only with a unique key on the login match) *)
        same_tenant st ~what:"insert" ~span ~hyps t
          (List.filter_map (fun (fk, rt) -> Option.map (fun (v : v) -> Printf.sprintf "(%s %s)" (own_now st.env rt) v.x) (List.assoc_opt fk pairs)) (vias st t));
        wrote st ("+" ^ t);
        triggered st t;
        (* the inserted row: scope_identity() names its identity column *)
        (* the insert may fail (a NOT NULL, a key, a conversion) and the batch go on, or end with
           every earlier write committed: what the row says holds only where [ok], never as a fact of the text *)
        let ok = const st.env "ins_ok" "Bool" in
        let n = new_row st.env ~table:t ~label:("inserted " ^ t) ok in
        (* an inserted row is never a login witness: the insert may have failed and the batch gone on *)
        st.env.nowit <- n.rid :: st.env.nowit;
        List.iter (fun (c, (v : v)) -> Option.iter (fun nv -> meet_types st ~what:"insert" nv v) (row_col st.env n c)) pairs;
        List.iter (fun (c, (v : v)) -> match row_col st.env n c with Some nv when nv.sort = v.sort -> axiom st.env (imp ok (conj [ Printf.sprintf "(= %s %s)" nv.n v.n; Printf.sprintf "(= %s %s)" nv.x v.x ])) | _ -> ()) pairs;
        (* a failed insert leaves scope_identity() as it was; a table without identity too *)
        match Option.bind (Sc.find_table st.env.schema t) (fun tb -> List.find_opt (fun (c : Sc.column) -> c.identity) tb.columns) with
        | Some c -> (
            match row_col st.env n c.cname with
            | Some v when v.sort = st.ident.sort || st.ident.n = "true" ->
                let p = st.ident in
                let id = { n = ite ok "false" p.n; x = (if p.n = "true" then v.x else ite ok v.x p.x); sort = v.sort } in join_width st.env id.x [ v.x; p.x ];
                st.ident <- share st "ident" id
            | _ -> st.ident <- fresh_v st "ident" "Int")
        | None -> ())
      else
        (* a local relation's columns may hold an identity (a table type's are unknown): after an
           insert into one, scope_identity() is any value *)
        st.ident <- fresh_v st "ident" "Int")
    rows

(* ---------- scripts and verdicts (06 §9) ---------- *)

(* the ground axioms over the row constants: unique keys and the FK owner functions *)
let ground st =
  let env = st.env in
  let snap r = match Sc.find_table env.schema r.table with Some tb when r.table <> "" && r.table.[0] <> '@' -> Some tb | _ -> None in
  let rows = List.rev env.rows in
  let owns = owner_tables env in
  let own_ax =
    List.concat_map
      (fun rt ->
        match Sc.find_table env.schema rt, tenant_col st rt with
        | Some tb, Some tc -> (
            match List.find_opt (fun (k : Sc.key) -> k.kind = Sc.Pk) tb.keys with
            | Some { kcols = [ pk ]; _ } ->
                List.filter_map
                  (fun ((r : row), _) ->
                    if r.table <> rt then None
                    else match row_col env r pk, row_col env r tc with
                      | Some p, Some o -> Some (imp (conj [ r.db; neg p.n ]) (Printf.sprintf "(= (%s %s) %s)" (own_of_row env r rt) p.x o.x))
                      | _ -> None)
                  rows
            | _ -> [])
        | _ -> [])
      owns
  in
  let rec pairs = function [] -> [] | x :: rest -> List.map (fun y -> (x, y)) rest @ pairs rest in
  let key_ax =
    List.concat_map
      (fun (((r1 : row), _), ((r2 : row), _)) ->
        let e1 = r1.db and e2 = r2.db in
        match snap r1 with
        (* a key relates two rows only when no write to the table came between them *)
        | Some tb when r1.table = r2.table && (let e r = epoch_at (Option.value (List.assoc_opt r.rid env.epoch) ~default:[]) r1.table in e r1 = e r2) ->
            let used = List.sort_uniq compare (List.map fst r1.cols @ List.map fst r2.cols) in
            List.iter (fun c -> ignore (row_col env r1 c); ignore (row_col env r2 c)) used;
            List.filter_map
              (fun (k : Sc.key) ->
                let kc = List.map lc k.kcols in
                match List.map (fun c -> (row_col env r1 c, row_col env r2 c)) kc with
                | l when List.for_all (function Some _, Some _ -> true | _ -> false) l ->
                    let prem = conj (e1 :: e2 :: List.map (function Some a, Some b -> key_eq a b | _ -> "true") l) in
                    let concl = conj (List.filter_map (fun c -> match row_col env r1 c, row_col env r2 c with Some a, Some b -> Some (pair_eq a b) | _ -> None) used) in
                    Some (imp prem concl)
                | _ -> None)
              tb.keys
        | _ -> [])
      (pairs rows)
  in
  let fns = List.concat_map (fun rt -> List.init (epoch_at env.writes rt + 1) (own_name rt)) owns in
  (fns, own_ax @ key_ax)

type verdict =
  | Proved
  | Counterexample of { model : (string * string) list; may_be_spurious : bool }
  | Unproved of string
  | Unparsed of string
  | Breach of string  (* a procedure body outside its contract (sql/policy-contract) *)

type result = { origin : string; span : span; verdict : verdict; script : string option }

let starts p s = String.length s >= String.length p && String.sub s 0 (String.length p) = p
let after p s = String.sub s (String.length p) (String.length s - String.length p)

(* through Source, so nl serve's trace holds a contract's body and a changed body re-checks *)
let read_body f = try Some (Source.read f) with Sys_error _ -> None

let new_env ?(body_text = read_body) ?ptys ?(pfull = []) ?(escape = false) ~policy ~schema src =
  { schema; policy; src; decls = []; axioms = []; names = []; rows = []; lits = []; counter = 0; uninterp = false; sorts = []; writes = []; epoch = []; nowit = []; refused = []; widths = [];
    called = []; creads = []; body_text; tvars = []; ptys; tyof = []; pfull; escape; live = [] }

(* the allowlist: a batch is provable only if every statement, at every depth and reachable or
   not, is a select, an insert/update/delete with no output into, a declare, a set @v, an if/else, a begin/end, a
   throw, a return or an exec (opaque); anything else refuses the whole batch *)
let rec allowlist env (sts : P.st list) =
  List.iter
    (fun (s : P.st) ->
      let no ?(live = false) m = (if live then refuse_live else refuse) env s.sspan (Printf.sprintf "%s (line %d): outside the checked subset" m (line_of env (fst s.sspan))) in
      let out = function Some { P.into = Some t; _ } -> no (Printf.sprintf "`output .. into %s`" t) | Some { P.into = None; _ } | None -> () in
      match s.st with
      | P.Declare _ | P.Declare_table _ | P.Set _ | P.Select _ | P.Return _ | P.Throw _ | P.Exec _ -> ()
      | P.Insert (_, _, _, o) | P.Update (_, _, _, _, o) | P.Delete (_, _, _, o) -> out o
      | P.If (_, a, b) -> allowlist env (a :: Option.to_list b)
      | P.Block l -> allowlist env l
      | P.Proc (_, _, b) -> allowlist env [ b ]
      | P.Set_option ws -> no ("`set " ^ String.concat " " ws ^ "`")
      | P.Try _ -> no "`begin try .. end catch`"
      | P.Tx w -> no (Printf.sprintf "`%s transaction`" w)
      | P.Merge _ -> no ~live:true "`merge`"
      | P.Unparsed { head; reason } -> no ~live:true (Printf.sprintf "`%s` (%s)" head reason))
    sts

(* the walked text: its obligations, goals evaluated (so every column they name is declared) *)
let new_st env = { env; scope = []; locals = []; params = []; ident = null_v; ambiguous = []; obligations = []; path = []; outer = []; nullext = []; ended = false; ctes = []; expanding = []; cur = (0, 0); dtypes = []; depths = []; fenced = false; in_if = false; touched = []; wheres = []; bound = None; eq_ok = []; vcond = [] }

(* SQL Server's pseudo-columns (`identitycol`, `rowguidcol`, `$identity`, `$rowguid`, `$action`,
   `$partition`, ..) bind by rules of their own (the identity column of a source, not a name): any such word or
   quoted name, in any position, refuses the batch; they are not modelled *)
let pseudo_cols env src =
  List.iter
    (fun (t : P.token) ->
      match t.tok with
      | P.Word w | P.Name w ->
          let w = lc w in
          if w = "identitycol" || w = "rowguidcol" || (String.length w > 0 && w.[0] = '$') then
            refuse_live env t.span (Printf.sprintf "`%s` (line %d): a pseudo-column is not checked" w (line_of env (fst t.span)))
      | P.Param _ | P.Sys _ | P.Temp _ | P.Str _ | P.Num _ | P.Positional _ | P.Op _ | P.Go -> ())
    (P.lex P.Mssql src)

(* the text's bytes and names. Printable ASCII, TAB, LF and a CR right before an LF, in a string literal too: so
   ASCII case folding is SQL Server's name comparison under a case-insensitive collation, and `--` ends where SQL
   Server ends it. A block comment: `/*` or `*/` outside a string refuses the batch (nesting, and a `--` or a
   quote inside one, are never relied on). A bracketed or quoted name is [A-Za-z_][A-Za-z0-9_]* (a trailing space,
   `]]`, `$`, `#`, `@` refuse), a procedure name in `exec` or `create procedure` may also hold `-` (it is matched
   only against a contract's name, exactly: a mismatch is no contract); an unquoted word holds no `$`, and no name
   is glued to `@`, `#` or `$` (SQL Server reads `a@b`, `@a#b` as one name) *)
let text_rules env src =
  let n = String.length src in
  let ok i = let c = src.[i] in (c >= ' ' && c <= '~') || c = '\t' || c = '\n' || (c = '\r' && i + 1 < n && src.[i + 1] = '\n') in
  let rec bad i = if i >= n then None else if ok i then bad (i + 1) else Some i in
  (match bad 0 with
   | Some i -> refuse_live env (i, i + 1) (Printf.sprintf "byte 0x%02x (line %d): only printable ASCII, TAB, LF and CRLF are checked" (Char.code src.[i]) (line_of env i))
   | None -> ());
  let toks = P.lex P.Mssql src in
  let in_str i = List.exists (fun (t : P.token) -> match t.tok with P.Str _ -> fst t.span <= i && i < snd t.span | _ -> false) toks in
  let rec comments i =
    if i + 1 < n then
      if ((src.[i] = '/' && src.[i + 1] = '*') || (src.[i] = '*' && src.[i + 1] = '/')) && not (in_str i) then
        refuse_live env (i, i + 2) (Printf.sprintf "`%s` (line %d): a block comment is not checked" (String.sub src i 2) (line_of env i))
      else comments (i + 1)
  in
  comments 0;
  let word_ok ~dash s =
    s <> "" && not (s.[0] >= '0' && s.[0] <= '9')
    && String.for_all (fun c -> (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || (c >= '0' && c <= '9') || c = '_' || (dash && c = '-')) s
  in
  let name_err (t : P.token) s = refuse_live env t.span (Printf.sprintf "`%s` (line %d): a name outside [A-Za-z_][A-Za-z0-9_]* is not checked" s (line_of env (fst t.span))) in
  let proc_head = function P.Word ("exec" | "execute" | "proc" | "procedure") -> true | _ -> false in
  let rec names prev = function
    | [] -> ()
    | (t : P.token) :: rest ->
        let dash =
          match prev with
          | p :: _ when proc_head p -> true
          | P.Op "." :: (P.Word d | P.Name d) :: p :: _ when lc d = "dbo" -> proc_head p
          | _ -> false
        in
        (match t.tok with
         | P.Name v -> if not (word_ok ~dash v) then name_err t v
         | P.Word w -> if String.contains w '$' then name_err t w
         | _ -> ());
        (match t.tok with
         | P.Word _ | P.Name _ | P.Param _ | P.Sys _ | P.Temp _ | P.Num _ ->
             let j = snd t.span in
             if j < n && (src.[j] = '@' || src.[j] = '#' || src.[j] = '$') then name_err t (String.sub src (fst t.span) (j + 1 - fst t.span))
         | _ -> ());
        names (t.tok :: prev) rest
  in
  names [] toks

(* every goal evaluated (so every column it names is declared), an alternative's too *)
let eval_obs st = List.rev_map (fun (o : obligation) -> let g = o.goal () in (o, g, Option.map (fun (h, a) -> (h, a ())) o.alt)) st.obligations

let walk_text ?body_text ?ptys ?pfull ~policy ~schema src =
  let env = new_env ?body_text ?ptys ?pfull ~policy ~schema src in
  let st = new_st env in
  let sts = P.parse P.Mssql src in
  (* under a typed check every placeholder of the text has a declared SQL type *)
  Option.iter
    (fun l ->
      List.iter
        (fun (p, i, j) ->
          if not (List.mem_assoc (lc (strip_at p)) l) then
            refuse env (i, j) (Printf.sprintf "`@%s` (line %d): no declared SQL type (the params' sqltype list), so no comparison is checked" (lc (strip_at p)) (line_of env i)))
        (P.placeholders P.Mssql src))
    ptys;
  text_rules env src;
  pseudo_cols env src;
  allowlist env sts;
  grammar env sts;
  List.iter (walk st) sts;
  (st, eval_obs st)

let script st ~owns ~ground hyps goal =
  let env = st.env in
  String.concat "\n"
    (List.map (fun s -> Printf.sprintf "(declare-sort %s 0)" s) env.sorts
    @ List.rev env.decls
    @ List.map (fun fn -> Printf.sprintf "(declare-fun %s (Int) Int)" fn) owns
    @ List.map (fun a -> Printf.sprintf "(assert %s)" a) (List.rev env.axioms @ ground)
    @ List.map (fun h -> Printf.sprintf "(assert %s)" h) (List.filter (( <> ) "true") hyps)
    @ [ Printf.sprintf "(assert (not %s))" goal; "(check-sat)" ])

(* the model, named by SQL source (06 §10: no internal name is shown) *)
let name_model st (m : Solver.model) =
  List.filter_map
    (function
      | Solver.Const { name; value; sort } when sort <> "Bool" -> Option.map (fun l -> (l, value)) (List.assoc_opt name st.env.names)
      | _ -> None)
    m
  |> List.sort_uniq compare

(* every obligation of a walked text decided; a refused batch: each refusal, and every obligation unproved by the
   first, no solver run. [prefix] names a procedure body's obligations *)
(* the size of a script, as its applications and declarations (each an open parenthesis) *)
let nodes s = let k = ref 0 in String.iter (fun c -> if c = '(' then incr k) s; !k
let node_budget = 200_000
let batch_budget = 4_000_000

let decide ?solver ~cache ~rlimit ?(prefix = "") st obs =
  let src = st.env.src in
  let rs =
    let owns, ground = ground st in
    match List.rev st.env.refused with
    | (m0, _) :: _ as refused ->
        (* a refused batch: each refusal, and every obligation unproved by the first, no solver run *)
        List.map (fun (m, span) -> { origin = m; span; verdict = Unparsed m; script = None }) (List.sort_uniq (fun (a, s) (b, t) -> compare (s, a) (t, b)) refused)
        @ List.map (fun ((o : obligation), _, _) -> { origin = (if starts unproved_marker o.origin then after unproved_marker o.origin else o.origin); span = o.ospan; verdict = Unproved ("the batch is refused: " ^ m0); script = None }) obs
    | [] ->
    let amb = List.map (fun (c, _) -> { origin = Printf.sprintf "`%s` is in two sources: qualify it" c; span = (0, String.length src); verdict = Unproved "ambiguous"; script = None }) (List.sort_uniq compare st.ambiguous) in
    let spent = ref 0 in
    amb
    @ List.map
        (fun ((o : obligation), goal, alt) ->
          if starts unproved_marker o.origin then { origin = after unproved_marker o.origin; span = o.ospan; verdict = Unproved (after unproved_marker o.origin); script = None }
          else
            let one hyps goal =
              let s = script st ~owns ~ground hyps goal in
              (* a script over the node budget is never sent; the batch has a budget too *)
              let k = nodes s in
              spent := !spent + k;
              let verdict =
                match solver with
                | _ when k > node_budget -> Unproved (Printf.sprintf "the obligation is %d nodes, over the budget of %d" k node_budget)
                | _ when !spent > batch_budget -> Unproved (Printf.sprintf "the batch is over its budget of %d nodes" batch_budget)
                | None -> Unproved "no solver"
                | Some sv -> (
                    match Solver.check sv ~cache ~rlimit ~script:s () with
                    | Solver.Unsat -> Proved
                    | Solver.Sat m -> Counterexample { model = name_model st m; may_be_spurious = st.env.uninterp }
                    | Solver.Timeout -> Unproved "timeout"
                    | Solver.Unknown r -> Unproved ("unknown: " ^ r))
              in
              (verdict, s)
            in
            (* an alternative proof (outer joins, way (b)) is tried only when the first fails; the
               first's verdict is reported when neither proves *)
            let verdict, s =
              match one o.hyps goal, alt with
              | ((Proved, _) as r), _ | r, None -> r
              | r, Some (h, g) -> ( match one h g with (Proved, _) as r2 -> r2 | _ -> r)
            in
            { origin = o.origin; span = o.ospan; verdict; script = Some s })
        obs
  in
  List.map (fun r -> { r with origin = prefix ^ r.origin }) rs

let local_table t = t = "" || t.[0] = '@' || t.[0] = '#'

(* a contract's body, checked once under its requires; its formals, outputs, reads and writes against the
   contract's. Returns the results and the contracted procedures its own execs name *)
let check_body ?solver ~cache ~rlimit ~body_text ~typed ~policy ~schema (pr : I.proc) =
  let env0 = new_env ~body_text ~policy ~schema "" in
  let res m v = { origin = Printf.sprintf "contract %s: %s" pr.pname m; span = (0, 0); verdict = v m; script = None } in
  match contract_body env0 pr with
  | Error "trusted" -> ([], [])
  | Error m -> ([ res m (fun m -> Unproved m) ], [])
  | Ok (src, n, formals, body) ->
      (* a typed caller checks the body with its formals' declared types *)
      let ptys = if typed then Some (List.map (fun (p, ty, _) -> (lc (strip_at p), lc (String.trim (List.hd (String.split_on_char '(' ty))))) formals) else None in
      let pfull = if typed then List.map (fun (p, ty, _) -> (lc (strip_at p), lc (String.trim ty))) formals else [] in
      let env = new_env ~body_text ?ptys ~pfull ~policy ~schema src in
      let st = new_st env in
      text_rules env src;
      pseudo_cols env src;
      allowlist env [ body ];
      (* the formals' types pass the same closed list (`type:..`, `st:proc-output`) as the body *)
      grammar env [ { P.st = P.Proc (n, formals, body); sspan = body.sspan } ];
      List.iter (fun f -> formal st f) formals;
      (match pr.requires with Some p -> st.path <- [ body_hyp st p ] | None -> ());
      walk st body;
      let obs = eval_obs st in
      let breach m = res m (fun m -> Breach m) in
      let touched =
        List.sort_uniq compare
          ((List.filter_map (fun ((r : row), _) -> if local_table r.table || r.label = witness_label then None else Some r.table) env.rows @ env.creads))
      in
      let breaches =
        (if n <> pr.pname then [ breach (Printf.sprintf "the body creates `%s`" n) ] else [])
        @ (match pr.params with Some ps when ps <> List.map (fun (p, _, _) -> "@" ^ p) formals -> [ breach "(params ..) differs from the body's formals" ] | _ -> [])
        @ List.filter_map (fun (p, _, out) -> if out && not (List.mem ("@" ^ p) pr.outputs) then Some (breach (Printf.sprintf "@%s is output in the body, not in (outputs ..)" p)) else None) formals
        @ List.filter_map
            (fun t ->
              if t = "*" then Some (breach "the body may write any table (an opaque statement or exec)")
              else if local_table t || List.mem t pr.pwrites then None
              else Some (breach (Printf.sprintf "the body writes `%s`, not in (writes ..)" t)))
            (written env.writes)
        @ List.filter_map (fun t -> if List.mem t pr.preads || List.mem t pr.pwrites then None else Some (breach (Printf.sprintf "the body reads `%s`, not in (reads ..)" t))) touched
      in
      (breaches @ decide ?solver ~cache ~rlimit ~prefix:(pr.pname ^ " body: ") st obs, env.called)

let check_text ?solver ?(cache = true) ?(rlimit = Solver.default_rlimit) ?(body_text = read_body) ?ptys ?pfull ~policy ~schema src =
  let st, obs = walk_text ~body_text ?ptys ?pfull ~policy ~schema src in
  let main = decide ?solver ~cache ~rlimit st obs in
  (* every contracted procedure the text reaches, its body checked once *)
  let rec bodies done_ acc = function
    | [] -> acc
    | n :: rest when List.mem n done_ -> bodies done_ acc rest
    | n :: rest -> (
        match contract st.env n with
        | None -> bodies (n :: done_) acc rest
        | Some pr ->
            let rs, called = check_body ?solver ~cache ~rlimit ~body_text ~typed:(ptys <> None) ~policy ~schema pr in
            bodies (n :: done_) (acc @ rs) (rest @ called))
  in
  main @ bodies [] [] st.env.called

(* a text under (sql-unchecked access ..). No obligation is made or decided and the
   model's limits (the accepted grammar, set operators, the allowlist's other forms) are waived; what stands is [live]:
   every table and column is in the schema snapshot (an unknown one, a 3- or 4-part name, a user or table-valued
   function, a statement the walker does not walk: refused), the text reads as SQL Server reads it (bytes, comments,
   names), and a login match column appears only as a direct operand of an `=` in a condition against a placeholder
   or a literal. A star argument over the login table, a write to a login match column, an exec of
   sp_executesql, of an uncontracted or a multi-part procedure, and an output item a select list would refuse are
   refused too. An output .. into names columns of its table, and a login match column there is a
   write; a contracted procedure's body is walked under these same refusals. Every statement is walked, after a return
   too; a walker failure refuses (fail closed) *)
let check_escaped ?(body_text = read_body) ~policy ~schema src =
  let live =
    try
      let env = new_env ~body_text ~escape:true ~policy ~schema src in
      let st = new_st env in
      let sts = P.parse P.Mssql src in
      text_rules env src;
      pseudo_cols env src;
      allowlist env sts;
      List.iter (walk st) sts;
      ignore (eval_obs st);
      (* the escape waives a contract's obligations at the call, not its body. Each contracted
         procedure the text reaches that has a body is walked under the same live refusals as the text (the snapshot,
         the text rules, the login column rules, a write to a login match column, the star, exec and output refusals), the execs inside it too,
         each procedure once (a cycle stops); a refusal is "NAME body: ..", its line the body's. A bodyless (trusted)
         contract stands; a body that cannot be read refuses (fail closed) *)
      let rec bodies done_ acc = function
        | [] -> acc
        | n :: rest when List.mem n done_ -> bodies done_ acc rest
        | n :: rest -> (
            match contract env n with
            | None -> bodies (n :: done_) acc rest
            | Some pr -> (
                let pre m = (Printf.sprintf "%s body: %s" pr.pname m, (0, String.length src)) in
                match contract_body env pr with
                | Error "trusted" -> bodies (n :: done_) acc rest
                | Error m -> bodies (n :: done_) (acc @ [ pre m ]) rest
                | Ok (bsrc, bn, formals, body) ->
                    let benv = new_env ~body_text ~escape:true ~policy ~schema bsrc in
                    let bst = new_st benv in
                    let bsts = [ { P.st = P.Proc (bn, formals, body); sspan = body.sspan } ] in
                    text_rules benv bsrc;
                    pseudo_cols benv bsrc;
                    allowlist benv bsts;
                    List.iter (walk bst) bsts;
                    ignore (eval_obs bst);
                    (* the body file must create the contracted procedure (check_body's
                       breach, live here) *)
                    let named = if bn <> pr.pname then [ pre (Printf.sprintf "the body creates `%s`, not `%s`" bn pr.pname) ] else [] in
                    bodies (n :: done_) (acc @ named @ List.map (fun (m, _) -> pre m) benv.live) (rest @ benv.called)))
      in
      env.live @ bodies [] [] env.called
    with e -> [ (Printf.sprintf "the text could not be walked (%s)" (Printexc.to_string e), (0, String.length src)) ]
  in
  List.map (fun (m, span) -> { origin = m; span; verdict = Unparsed m; script = None }) (List.sort_uniq (fun (a, s) (b, t) -> compare (s, a) (t, b)) live)

(* ---------- the phase: every Mssql query literal of a file importing a policy ---------- *)

let clip = Sql_check.clip

let hint t = { Diag.title = t; applicability = Diag.Hint; kind = None; cls = Diag.Local; edits = [] }

(* the counterexample in the message: the integer values first (opaque labels carry nothing a reader can use) *)
let model_text model =
  let ints, rest = List.partition (fun (_, v) -> v <> "" && (v.[0] = '-' || (v.[0] >= '0' && v.[0] <= '9'))) model in
  String.concat ", " (List.map (fun (l, v) -> l ^ "=" ^ v) (ints @ rest))

(* an obligation of a procedure body is "NAME body: ORIGIN" *)
let bare o =
  let k = " body: " in
  let n = String.length k in
  let rec go i = if i + n > String.length o then o else if String.sub o i n = k then String.sub o (i + n) (String.length o - i - n) else go (i + 1) in
  go 0

let to_diag ~(lit : Tast.expr) ~text (r : result) =
  let mk code ?obligation ?counterexample ~fixes msg = Diag.make ~code ~span:lit.loc ~path:lit.path ~fixes ?obligation ?counterexample (clip 160 msg) in
  let obligation v = `Assoc [ ("origin", `String r.origin); ("solver", `String "z3"); ("verdict", `String v) ] in
  match r.verdict with
  | Proved -> None
  | Counterexample { model; may_be_spurious } when starts "same-tenant " (bare r.origin) ->
      (* the via owners of a new or re-pointed link row may differ *)
      Some
        (mk "sql/policy-access" ~obligation:(obligation "sat")
           ~counterexample:(`Assoc [ ("model", `Assoc (List.map (fun (l, v) -> (l, `String v)) model)); ("may_be_spurious", `Bool may_be_spurious) ])
           ~fixes:[ hint "add_guard: both via owners from one sign-in row"; hint "a unique key on the login match columns"; hint "sql_unchecked: (sql-unchecked access \"reason\") on the val" ]
           (Printf.sprintf "`%s` may link rows of two principals: %s" r.origin (model_text model)))
  | Counterexample _ when starts "match-column " (bare r.origin) ->
      (* who may come to hold the staff address, or a login's credentials, is outside the proof *)
      Some
        (mk "sql/policy-access" ~obligation:(obligation "sat")
           ~fixes:[ hint "write no login or staff match column from a query: no escape admits it; the one route is a bodyless trusted (procedure ..) contract in the policy, counted in trust.sql_unchecked" ]
           (Printf.sprintf "`%s`: a write to a login or staff match column decides who signs in as whom, or who is staff" r.origin))
  | Counterexample { model; may_be_spurious } ->
      Some
        (mk "sql/policy-access" ~obligation:(obligation "sat")
           ~counterexample:(`Assoc [ ("model", `Assoc (List.map (fun (l, v) -> (l, `String v)) model)); ("may_be_spurious", `Bool may_be_spurious) ])
           ~fixes:[ hint "add_where_conjunct: and T.account_id = @account_id"; hint "add_guard: an if exists (..) on the owner"; hint "sql_unchecked: (sql-unchecked access \"reason\") on the val" ]
           (Printf.sprintf "`%s` may touch a row of another principal: %s" r.origin (model_text model)))
  | Unproved m when m = "ambiguous" -> Some (mk "sql/policy-ambiguous" ~fixes:[ hint "qualify the column with its alias" ] r.origin)
  | Unproved m ->
      Some (mk "sql/policy-unproved" ~obligation:(obligation "unknown") ~fixes:[ hint "declare_contract: a (procedure ..) clause"; hint "sql_unchecked: (sql-unchecked access \"reason\") on the val" ] m)
  | Unparsed m ->
      ignore text;
      Some (mk "sql/policy-unparsed" ~fixes:[ hint "rewrite the statement in the parsed subset"; hint "sql_unchecked: (sql-unchecked access \"reason\") on the val" ] (m ^ ": unproved"))
  | Breach _ ->
      Some
        (mk "sql/policy-contract" ~fixes:[ hint "declare what the body reads, writes and assigns in the (procedure ..) clause"; hint "or change the body to keep the contract" ]
           (Printf.sprintf "%s (the body breaks its contract)" r.origin))

(* a refused batch reports its refusals, whatever tables it names; its obligations are not shown *)
let reported (rs : result list) =
  match List.filter (fun r -> match r.verdict with Unparsed _ -> true | _ -> false) rs with [] -> rs | l -> l

let mentions (f : Tast.file) = List.exists (fun (i : Tast.import) -> i.ipolicies <> []) f.imports

let principal_params policy =
  List.filter_map
    (fun (c : I.clause) -> match c.c with I.Staff_clause { param; ty; _ } | I.Principal_param { param; ty } -> Some (lc (strip_at param), ty) | _ -> None)
    policy.I.clauses

(* ---------- the staff and principal premises, on resolved identities ---------- *)

(* the policy's TYPE as the type checker's path from the file's root: "Staff.email" is {modpath = ["Staff"]; name =
   "email"}; a one-segment name is None (declared outside a module) *)
let type_path ty =
  match List.rev (String.split_on_char '.' ty) with name :: (_ :: _ as rmp) -> Some { Ty.modpath = List.rev rmp; name } | _ -> None

let item_name = function Tast.TModule { name; _ } | Tast.TModuleApp { name; _ } | Tast.TFunctor { name; _ } -> Some name | _ -> None

(* every module name of the file, at any depth *)
let rec module_names tops = List.concat_map (function Tast.TModule { name; body; _ } | Tast.TFunctor { name; body; _ } -> name :: module_names body | t -> Option.to_list (item_name t)) tops

(* the module [path] names from the file's root, through module bodies only, each step exactly one module of
   its scope: the definition the type checker resolved the path to *)
let rec mint_module path tops =
  match path with
  | [] -> Error "it is declared outside a module with a signature"
  | m :: rest -> (
      match List.filter (fun t -> item_name t = Some m) tops with
      | [ Tast.TModule { sg; body; _ } ] -> if rest = [] then Ok (sg, body) else mint_module rest body
      | [] -> Error (Printf.sprintf "no module `%s` of this file declares it" m)
      | _ -> Error (Printf.sprintf "`%s` is not exactly one plain module of its scope" m))

type mint = { mval : string; mkind : [ `Deploy | `Constant ]; msite : Loc.span }

let rec params_result (t : Ty.t) = match Ty.repr t with Ty.TArrow (_, a, b) -> let ps, r = params_result b in (a :: ps, r) | r -> ([], r)

(* [n] anywhere in [t] (a row counts: its payloads may hold it) *)
let rec mentions_name n (t : Ty.t) =
  match Ty.repr t with
  | Ty.TCon (q, l) -> q.name = n || List.exists (mentions_name n) l
  | Ty.TArrow (_, a, b) -> mentions_name n a || mentions_name n b
  | Ty.TTuple l -> List.exists (mentions_name n) l
  | Ty.TRow _ -> true
  | Ty.TVar _ -> false

let rec has_arrow (t : Ty.t) = match Ty.repr t with Ty.TArrow _ -> true | Ty.TCon (_, l) | Ty.TTuple l -> List.exists has_arrow l | Ty.TRow _ -> true | Ty.TVar _ -> false
let con mp n (t : Ty.t) = match Ty.repr t with Ty.TCon (q, []) -> q.modpath = mp && q.name = n | _ -> false

(* a producer's result is exactly TYPE, (option TYPE) or (result TYPE string) *)
let producer_shape is_t (r : Ty.t) =
  is_t r
  ||
  match Ty.repr r with
  | Ty.TCon ({ modpath = []; name = "option" }, [ a ]) -> is_t a
  | Ty.TCon ({ modpath = []; name = "result" }, [ a; e ]) -> is_t a && con [] "string" e
  | _ -> false

(* a module value a producer may read: immutable data (base types, option, list, result, tuples, TYPE) *)
let rec plain_data (tp : Ty.path) (t : Ty.t) =
  match Ty.repr t with
  | Ty.TCon (q, l) ->
      (q = tp || (q.modpath = [] && (q.name = tp.name || List.mem q.name [ "string"; "int"; "bool"; "char"; "float"; "unit"; "option"; "list"; "result" ])))
      && List.for_all (plain_data tp) l
  | Ty.TTuple l -> List.for_all (plain_data tp) l
  | Ty.TArrow _ | Ty.TRow _ | Ty.TVar _ -> false

(* the hook's body rule for every producer. Its body, and the body of every module definition it
   reaches, names only locals, the prelude and definitions of the mint module that obey the same rule; a module
   value it reads is immutable data. No program value, no import, no definition outside the module: what a
   producer computes is a function of the environment it is handed (Eio.env) and literals *)
let producer_prelude_allowlist =
  [ ([ "Eio"; "Stdenv" ], `Only "getenv?"); ([], `Pure); ([ "String" ], `Pure); ([ "Option" ], `Pure); ([ "Result" ], `Pure); ([ "List" ], `Pure);
    ([ "Char" ], `Pure) ]

(* a prelude value by its module path and OCaml name: its nl name, and whether a producer may call it
   (an entry of [producer_prelude_allowlist]: the one name, or any value of the module with the (pure) attribute) *)
let producer_prelude path ml pure =
  let rec descend (m : Env.modenv) = function [] -> Some m | s :: r -> Option.bind (Hashtbl.find_opt m.modules s) (fun m -> descend m r) in
  let name =
    match descend (Env.prelude ()) path with
    | Some m -> Hashtbl.fold (fun k (v : Env.value_info) acc -> if acc = None && v.ml_name = ml then Some k else acc) m.values None
    | None -> None
  in
  let shown = String.concat "." (path @ [ Option.value name ~default:ml ]) in
  let ok = List.exists (fun (p, k) -> p = path && match k with `Only n -> name = Some n | `Pure -> pure) producer_prelude_allowlist in
  (shown, ok)

let producer_body ~(tp : Ty.path) body n =
  let defs =
    List.concat_map
      (function
        | Tast.TFn fs -> List.map (fun (fn : Tast.fn) -> (fn.name, (None, fn.body))) fs
        | Tast.TVal { name; ty; body; _ } -> [ (name, (Some ty, body)) ]
        | _ -> [])
      body
  in
  let seen = Hashtbl.create 8 in
  let rec visit who n =
    if Hashtbl.mem seen n then Ok ()
    else (
      Hashtbl.add seen n ();
      match List.assoc_opt n defs with
      | None -> Error (Printf.sprintf "`%s` reads `%s`, which is not a definition of its module" who n)
      | Some (Some ty, _) when not (plain_data tp ty) ->
          Error (Printf.sprintf "`%s` reads `%s`, a module value of type %s: a producer reads only immutable data" who n (Ty.to_string ty))
      | Some (_, b) ->
          let bad = ref None in
          Infer.iter_expr
            (fun (x : Tast.expr) ->
              if !bad = None then
                match x.e with
                | Tast.Var { nli = Some { origin = `Prelude; _ }; path; ml; pure; _ } -> (
                    match producer_prelude path ml pure with
                    | _, true -> ()
                    | shown, false ->
                        bad := Some (Printf.sprintf "`%s` calls `%s`: a producer calls only the environment reader and pure String, Option, Result, List, Char and operator values" n shown))
                | Tast.Var { def = None; nli = None; path = []; _ } -> ()
                | Tast.Var { def = Some d; _ } when List.length d = List.length tp.modpath + 1 && List.filteri (fun i _ -> i < List.length tp.modpath) d = tp.modpath -> (
                    match visit n (List.nth d (List.length tp.modpath)) with Ok () -> () | Error m -> bad := Some m)
                | Tast.Var { def; nli; path; ml; _ } ->
                    let shown = match def, nli with Some d, _ -> d | None, Some vi when vi.vpath <> [] -> vi.vpath | _ -> path @ [ ml ] in
                    bad := Some (Printf.sprintf "`%s` reads `%s`: a producer computes from its arguments, literals, its module and the prelude only" n (String.concat "." shown))
                | _ -> ())
            b;
          match !bad with None -> Ok () | Some m -> Error m)
  in
  visit n n

(* the module that declares TYPE is the trusted mint; its signature is bounded by shape. In the signature's own
   scope TYPE is the unqualified [name]. A val whose type holds TYPE anywhere but as a whole parameter (a result, an
   option/result/list/tuple of it, a callback's argument, a ref) is a PRODUCER: allowed only when every parameter is
   [unit] or [Eio.env] (a capability the program cannot build from data); none, or only units, is a [constant],
   counted. TYPE-to-sql is (-> TYPE Sql.value), its body a function of its argument only. Any other val is a READER: it
   takes TYPE, no function, and returns bool, string or Sql.value. Nothing else is exported, and the module is flat *)
let mint_check ~(typedefs : Tast.typedef list) (tp : Ty.path) sg body =
  let name = tp.name in
  let hook = name ^ "-to-sql" in
  let is_t = con [] name in
  let ( let* ) = Result.bind in
  let* items = match sg with Some items -> Ok items | None -> Error "its module has no signature, so the type is transparent" in
  let* () =
    match List.find_opt (function Tast.SigType (n, _, _, _, _) -> n = name | _ -> false) items with
    | Some (Tast.SigType (_, _, None, _, _)) -> Ok ()
    | Some _ -> Error "its signature shows its definition"
    | None -> Error "its signature does not export it"
  in
  let* () =
    if List.exists (function Tast.TModule _ | Tast.TModuleApp _ | Tast.TFunctor _ | Tast.TOpen _ | Tast.TSig _ -> true | _ -> false) body then
      Error "its module holds a module or an open: a mint module is flat"
    else Ok ()
  in
  (* a value of TYPE never changes once made: no reader can rewrite what the hook sends. Its definition is an alias of,
     or a record of immutable fields of, string, int or bool *)
  let* () =
    let base t = con [] "string" t || con [] "int" t || con [] "bool" t in
    match List.find_opt (fun (d : Tast.typedef) -> d.dpath = tp) typedefs with
    | Some { ddef = `Record fs; _ } when List.for_all (fun (_, t, m) -> (not m) && base t) fs -> Ok ()
    | Some { ddef = `Alias t; _ } when base t -> Ok ()
    | _ -> Error (Printf.sprintf "its definition is not immutable: %s is an alias or a record of immutable string, int or bool fields" name)
  in
  let* () =
    let fns = List.concat_map (function Tast.TFn fs -> fs | _ -> []) body in
    match List.filter (fun (fn : Tast.fn) -> fn.name = hook) fns with
    | [ fn ] ->
        let reads = ref false in
        Infer.iter_expr
          (fun (e : Tast.expr) -> match e.e with Tast.Var { def = Some _; _ } | Tast.Var { nli = Some { origin = `Import _; _ }; _ } -> reads := true | _ -> ())
          fn.body;
        if !reads then Error (Printf.sprintf "`%s` reads a value of the program: the hook is a function of its argument only" hook) else Ok ()
    | _ -> Error (Printf.sprintf "`%s` is not one fn of its module" hook)
  in
  List.fold_left
    (fun acc it ->
      let* l = acc in
      match it with
      | Tast.SigType (n, _, _, _, _) when n = name -> Ok l
      | Tast.SigType (n, _, _, _, _) -> Error (Printf.sprintf "its signature exports the type `%s`: a mint module exports %s and vals only" n name)
      | Tast.SigMeasure (n, _, _, _) -> Error (Printf.sprintf "its signature exports the measure `%s`" n)
      | Tast.SigInvariant _ -> Ok l
      | Tast.SigVal (n, (s : Ty.scheme), w) -> (
          let ps, r = params_result s.body in
          if n = hook then match ps with [ p ] when is_t p && con [ "Sql" ] "value" r -> Ok l | _ -> Error (Printf.sprintf "`%s` is not (-> %s Sql.value)" n name)
          else if mentions_name name r || List.exists (fun p -> mentions_name name p && not (is_t p)) ps then
            match List.find_opt (fun p -> not (con [] "unit" p || con [ "Eio" ] "env" p)) ps with
            | Some p -> Error (Printf.sprintf "`%s` makes one from a %s" n (Ty.to_string p))
            | None when not (producer_shape is_t r) ->
                (* a function, collection, query or ref of TYPE would carry a mint out of the module *)
                Error (Printf.sprintf "`%s` returns %s: a producer returns %s, (option %s) or (result %s string)" n (Ty.to_string r) name name name)
            | None ->
                let* () = producer_body ~tp body n in
                Ok ({ mval = n; mkind = (if List.exists (con [ "Eio" ] "env") ps then `Deploy else `Constant); msite = fst w.wsite } :: l)
          else if not (List.exists is_t ps) then Error (Printf.sprintf "`%s` takes no %s: a mint module exports its producers, its hook and readers" n name)
          else if List.exists has_arrow ps then Error (Printf.sprintf "`%s` takes a function" n)
          else if not (con [] "bool" r || con [] "string" r || con [ "Sql" ] "value" r) then Error (Printf.sprintf "`%s` returns %s: a reader returns bool, string or Sql.value" n (Ty.to_string r))
          else Ok l))
    (Ok []) items
  |> Result.map List.rev

(* the names a mint signature's shape rule reads as the prelude's: no module or type of the file may take them *)
let reserved_modules = [ "Sql"; "Eio" ]
let reserved_types = [ "unit"; "bool"; "string"; "int"; "char"; "float"; "option"; "list"; "result" ]

let rec type_names tops =
  List.concat_map
    (function
      | Tast.TType ds -> List.map (fun (d : Ast.tydecl) -> d.tname.name) ds
      | Tast.TModule { body; _ } | Tast.TFunctor { body; _ } -> type_names body
      | _ -> [])
    tops

(* TYPE resolved to its definition, the mint rule over its module; the module's producers, or why not *)
let premise (f : Tast.file) ty =
  match type_path ty with
  | None -> Error "it is declared outside a module with a signature"
  | Some tp -> (
      let head = List.hd tp.modpath in
      let shadow = List.filter (fun m -> List.mem m reserved_modules) (module_names f.tops) @ List.filter (fun t -> List.mem t reserved_types) (type_names f.tops) in
      match List.find_opt (fun (i : Tast.import) -> List.hd (String.split_on_char '.' i.imodule) = head || i.imodule = String.concat "." tp.modpath) f.imports, shadow with
      | Some i, _ when i.imodule = String.concat "." tp.modpath ->
          (* a bodiless TYPE has no module body to bound; refused, not half supported *)
          Error "it is declared in an imported .nli: a policy TYPE is a module of this file"
      | Some i, _ -> Error (Printf.sprintf "the import `%s` shares the name `%s`" i.imodule head)
      | None, n :: _ -> Error (Printf.sprintf "this file declares `%s`, which the mint rule reads as the prelude's" n)
      | None, [] -> ( match mint_module tp.modpath f.tops with Error e -> Error e | Ok (sg, body) -> Result.map (fun ms -> (tp, ms)) (mint_check ~typedefs:f.typedefs tp sg body)))

(* every producer of every policy TYPE of the file: (kind, site, text); a constant is counted, a deploy one listed *)
let mints (f : Tast.file) =
  match List.concat_map (fun (i : Tast.import) -> i.ipolicies) f.imports with
  | [] -> []
  | p :: _ ->
      let tys = List.sort_uniq compare (List.filter_map (fun (c : I.clause) -> match c.c with I.Staff_clause { ty; _ } | I.Principal_param { ty; _ } -> Some ty | _ -> None) p.I.clauses) in
      List.concat_map
        (fun ty ->
          match premise f ty with
          | Error _ -> []
          | Ok (tp, ms) ->
              List.map
                (fun m ->
                  let mv = String.concat "." (tp.modpath @ [ m.mval ]) in
                  match m.mkind with
                  | `Constant -> ("mint-constant", m.msite, Printf.sprintf "%s %s: a %s by signature shape from nothing (no argument or unit), trusted as a principal wherever it flows" p.I.name mv ty)
                  | `Deploy -> ("mint-deploy", m.msite, Printf.sprintf "%s %s: a %s by signature shape from the environment (Eio.env); what it computes from it is trusted" p.I.name mv ty))
                ms)
        tys

(* the resolved type of the field [fname] of the params record, when the record is a type of this file *)
let field_type (f : Tast.file) (params : Tast.expr) fname =
  match Ty.repr params.ty with
  | Ty.TArrow (_, p, _) -> (
      match Ty.repr p with
      | Ty.TCon (rp, _) ->
          List.find_map
            (fun (d : Tast.typedef) -> if d.dpath = rp then match d.ddef with `Record fs -> List.find_map (fun (n, t, _) -> if n = fname then Some t else None) fs | _ -> None else None)
            f.typedefs
      | _ -> None)
  | _ -> None

let top_fns (f : Tast.file) =
  let rec go mp tops =
    List.concat_map
      (function
        | Tast.TFn fs -> List.map (fun (fn : Tast.fn) -> (mp @ [ fn.name ], fn)) fs
        | Tast.TModule { name; body; _ } | Tast.TFunctor { name; body; _ } -> go (mp @ [ name ]) body
        | _ -> [])
      tops
  in
  go [] f.tops

(* the params encoder is the one-parameter fn of the file its resolved definition path names,
   whose body is a list of (tuple "name" value), and whose one item named [wire] (exactly; no other item equal to
   it ignoring case) is (TYPE-to-sql (. v FIELD)), the hook resolving to TYPE's own module; else why not *)
let encoder_why (f : Tast.file) (params : Tast.expr) ~wire ~field ~(tp : Ty.path) =
  let u = Sql_check.unwrap in
  let hook = tp.modpath @ [ tp.name ^ "-to-sql" ] in
  match (u params).e with
  | Tast.Var { def = Some d; _ } -> (
      match List.filter (fun (p, _) -> p = d) (top_fns f) with
      | [ (_, { params = [ (v, _) ]; body; _ }) ] -> (
          match (u body).e with
          | Tast.List els -> (
              let item e = match (u e).e with Tast.Tuple [ k; x ] -> (match (u k).e with Tast.Lit (Ast.LString s) -> Some (s, x) | _ -> None) | _ -> None in
              let items = List.map item els in
              if List.mem None items then Some "an item of its list is not (tuple \"name\" value)"
              else
                match List.filter (fun (s, _) -> lc s = lc wire) (List.filter_map Fun.id items) with
                | [ (s, x) ] when s = wire -> (
                    let ok_hook h = match (u h).e with Tast.Var { def = Some hd; _ } -> hd = hook | _ -> false in
                    let ok_arg a = match (u a).e with Tast.Field (o, fl, _, _) -> fl = field && (match (u o).e with Tast.Var { ml; def = None; _ } -> ml = v | _ -> false) | _ -> false in
                    match (u x).e with
                    | Tast.App (h, [ a ]) when ok_hook h && ok_arg a -> None
                    | _ -> Some (Printf.sprintf "its `%s` item is not (%s (. v %s))" wire (String.concat "." hook) field))
                | [ (s, _) ] -> Some (Printf.sprintf "its item `%s` is not spelled `%s`" s wire)
                | [] -> Some (Printf.sprintf "it binds no `%s`" wire)
                | _ -> Some (Printf.sprintf "it binds `%s` twice" wire))
          | _ -> Some "its body is not a list literal")
      | _ -> Some "it is not a one-parameter fn of this file")
  | _ -> Some "it is not a named fn of this file"

(* the declared SQL type of each placeholder, from a query's sqltype-list argument read as
   the runtime reads it ({!Sql_check.ptypes_literal}): every element (tuple "NAME" (Sql.T ..)) with a constructor
   form this checker types, no name twice ignoring case; [Error why] refuses the query *)
let sqltype_base (e : Tast.expr) =
  let u = Sql_check.unwrap in
  match (u e).e with
  | Tast.Ctor { ml; args; _ } -> (
      let arg = match args with [ a ] -> (match (u a).e with Tast.Ctor { ml; _ } -> Some ml | _ -> None) | _ -> None in
      match ml, arg with
      | "Bit", _ -> Some "bit"
      | "Int", Some "I1" -> Some "tinyint" | "Int", Some "I2" -> Some "smallint" | "Int", Some "I4" -> Some "int" | "Int", Some "I8" -> Some "bigint"
      | "Float", Some "F4" -> Some "real" | "Float", Some "F8" -> Some "float"
      | "Decimal", _ -> Some "decimal" | "Nvarchar", _ -> Some "nvarchar" | "Varchar", _ -> Some "varchar" | "Guid", _ -> Some "uniqueidentifier"
      | "Date", _ -> Some "date" | "Datetime2", _ -> Some "datetime2" | "Datetimeoffset", _ -> Some "datetimeoffset" | "Varbinary", _ -> Some "varbinary"
      | _ -> None)
  | _ -> None

(* a sqltype with its length, precision or scale, as the runtime declares it to sp_executesql; None
   where an argument is not a literal *)
let sqltype_text (e : Tast.expr) =
  let u = Sql_check.unwrap in
  let int_of a = match (u a).e with Tast.Lit (Ast.LInt n) -> Some (string_of_int n) | _ -> None in
  match sqltype_base e, (u e).e with
  | Some b, Tast.Ctor { args; _ } -> (
      match b, args with
      | ("nvarchar" | "varchar" | "varbinary"), [ a ] -> (
          match (u a).e with
          | Tast.Ctor { ml = "None"; _ } -> Some (b ^ "(max)")
          | Tast.Ctor { ml = "Some"; args = [ n ]; _ } -> Option.map (fun n -> b ^ "(" ^ n ^ ")") (int_of n)
          | _ -> None)
      | "decimal", [ p; s ] -> (match int_of p, int_of s with Some p, Some s -> Some (Printf.sprintf "decimal(%s,%s)" p s) | _ -> None)
      | ("datetime2" | "datetimeoffset"), [ p ] -> Option.map (fun p -> b ^ "(" ^ p ^ ")") (int_of p)
      | _ -> Some b)
  | Some b, _ -> Some b
  | None, _ -> None

let declared_pfull (f : Tast.file) (e : Tast.expr) =
  match Sql_check.ptypes_literal (Sql_check.top_vals f) e with
  | Error _ -> []
  | Ok l -> List.filter_map (fun (n, t) -> Option.map (fun t -> (lc n, t)) (sqltype_text t)) l

(* an identity placeholder (a login or staff match, a principal param) of a character type is sent at
   the family's widest length or max: the snapshot holds no column lengths, so no shorter length is shown to keep
   the value the column is compared with *)
let identity_type_ok ty =
  match type_parts ty with
  | "nvarchar", [ ("max" | "4000") ] | "varchar", [ ("max" | "8000") ] -> true
  | b, _ -> family b <> "character"

let declared_ptypes (f : Tast.file) (e : Tast.expr) =
  match Sql_check.ptypes_literal (Sql_check.top_vals f) e with
  | Error why -> Error why
  | Ok l -> (
      match List.find_opt (fun (_, t) -> sqltype_base t = None) l with
      | Some (n, _) -> Error (Printf.sprintf "the type of `%s` is no constructor form this checker reads" n)
      | None -> (
          let l = List.map (fun (n, t) -> (lc n, Option.get (sqltype_base t))) l in
          match List.find_opt (fun (n, _) -> List.length (List.filter (fun (n', _) -> n' = n) l) > 1) l with
          | Some (n, _) -> Error (Printf.sprintf "it names `%s` twice (ignoring case)" n)
          | None -> Ok l))

let check_file ~(solver : unit -> Solver.t option) ~cache ~rlimit (f : Tast.file) : Diag.t list =
  match List.concat_map (fun (i : Tast.import) -> i.ipolicies) f.imports with
  | [] -> []
  | policy :: _ -> (
      match I.load policy with
      | Error _ -> [] (* reported by the sql phase (fail closed there) *)
      | Ok schema ->
          let fields = Sql_check.record_fields f in
          let escaped = ref [] in
          List.iter
            (fun (_, body, kinds) -> if List.mem_assoc "access" kinds then escaped := Sql_check.escaped_nodes body @ !escaped)
            (Sql_check.unchecked_items f);
          let acc = ref [] in
          let visit (e : Tast.expr) =
            match e.e with
            | Tast.App (h, text :: _ :: _) when List.memq e !escaped && (match Sql_check.prelude_ml (Sql_check.unwrap h) with Some ml -> Sql_check.query_ctor_ml ml && starts "Nl_rt.Sql.mssql_" ml | None -> false) -> (
                (* an access escape waives the proof, not the snapshot nor a login column carried out *)
                let lit = Sql_check.unwrap text in
                match lit.e with
                | Tast.Lit (Ast.LString s) ->
                    List.iter
                      (fun (r : result) ->
                        acc :=
                          Diag.make ~code:"sql/policy-unparsed" ~span:lit.loc ~path:lit.path
                            ~fixes:[ hint "fix the text: (sql-unchecked access ..) waives the access proof, not the schema snapshot or a login column carried out" ]
                            (clip 160 (r.origin ^ ": refused under the access escape"))
                          :: !acc)
                      (check_escaped ~policy ~schema s)
                | _ -> ())
            | Tast.App (h, text :: params :: _) when (not (List.memq e !escaped)) && (match Sql_check.prelude_ml (Sql_check.unwrap h) with Some ml -> Sql_check.query_ctor_ml ml && starts "Nl_rt.Sql.mssql_" ml | None -> false) -> (
                match (Sql_check.unwrap text).e with
                | Tast.Lit (Ast.LString s) ->
                    let lit = Sql_check.unwrap text in
                    (* a principal placeholder's field has the declared type *)
                    let rec_fields =
                      match Ty.repr params.ty with
                      | Ty.TArrow (_, p, _) -> ( match Ty.repr p with Ty.TCon (path, _) -> Option.value (List.assoc_opt path fields) ~default:[] | _ -> [])
                      | _ -> []
                    in
                    let used = List.map (fun (p, _, _) -> lc p) (P.placeholders P.Mssql s) in
                    List.iter
                      (fun (p, ty) ->
                        let principal_type fix msg = acc := Diag.make ~code:"sql/policy-principal-type" ~span:params.loc ~path:params.path ~fixes:[ hint fix ] (clip 160 msg) :: !acc in
                        match List.find_opt (fun (_, w, _) -> lc w = p) rec_fields with
                        | Some (fname, w, _) when List.mem p used -> (
                            (* the field's type as the type checker resolved it is TYPE's definition *)
                            match field_type f params fname, type_path ty with
                            | None, _ ->
                                principal_type "declare the params record in this file"
                                  (Printf.sprintf "`@%s`: the params record is no record type of this file, so its field's type is not resolved" p)
                            | Some t, tp when (match Ty.repr t, tp with Ty.TCon (q, []), Some tp -> q <> tp | _ -> true) ->
                                principal_type (Printf.sprintf "give the field `%s` the type %s" fname ty)
                                  (Printf.sprintf "`@%s` is `%s` in the params record; the policy needs `%s`" p (Ty.to_string t) ty)
                            | Some _, _ -> (
                                (* the mint rule over TYPE's module, the encoder binding exactly that field *)
                                match premise f ty with
                                | Error why ->
                                    principal_type (Printf.sprintf "make %s abstract in a flat module whose producers take only unit or Eio.env" ty)
                                      (Printf.sprintf "`@%s`: `%s` is not opaque to the program: %s" p ty why)
                                | Ok (tp, _) -> (
                                    match encoder_why f params ~wire:w ~field:fname ~tp with
                                    | Some why ->
                                        principal_type (Printf.sprintf "bind \"%s\" as (%s-to-sql (. v %s)), or derive the encoder" w ty fname)
                                          (Printf.sprintf "`@%s`: the params encoder does not send the field `%s`: %s" p fname why)
                                    | None -> ())))
                        | _ -> ())
                      (principal_params policy);
                    (* a sqltype list the checker cannot read as the runtime does refuses the query *)
                    (match match e.e with Tast.App (_, _ :: _ :: pt :: _) -> declared_ptypes f pt | _ -> Error "no sqltype list" with
                    | Error why ->
                        acc :=
                          Diag.make ~code:"sql/policy-unparsed" ~span:lit.loc ~path:lit.path ~fixes:[ hint "pass a literal list of (tuple \"NAME\" (Sql.T ..)), or a top-level val holding one" ]
                            (clip 160 (Printf.sprintf "the sqltype list: %s: unproved" why))
                          :: !acc
                    | Ok ptys ->
                    let pfull = match e.e with Tast.App (_, _ :: _ :: pt :: _) -> declared_pfull f pt | _ -> [] in
                    List.iter
                      (fun p ->
                        let n = lc (strip_at p) in
                        match List.assoc_opt n ptys with
                        | Some b when family b = "character" && not (match List.assoc_opt n pfull with Some t -> identity_type_ok t | None -> false) ->
                            let t = Option.value (List.assoc_opt n pfull) ~default:b in
                            acc :=
                              Diag.make ~code:"sql/policy-principal-type" ~span:params.loc ~path:params.path
                                ~fixes:[ hint (Printf.sprintf "declare \"%s\" (Sql.%s None)" n (if b = "varchar" then "Varchar" else "Nvarchar")) ]
                                (clip 160 (Printf.sprintf "`@%s` is declared `%s`: an identity is declared max or its family's widest length; no column length is known" n t))
                              :: !acc
                        | _ -> ())
                      (List.filter (fun p -> List.mem (lc (strip_at p)) used) (identity_params_of policy));
                    let rs = check_text ?solver:(solver ()) ~cache ~rlimit ~ptys ~pfull ~policy ~schema s in
                    List.iter (fun r -> Option.iter (fun d -> acc := d :: !acc) (to_diag ~lit ~text:s r)) (reported rs))
                | _ -> ())
            | _ -> ()
          in
          List.iter (Infer.iter_expr visit) (Sql_check.roots f);
          Diag.sort !acc)

(* under --no-refine no obligation is decided; the covered literals are counted as trust.sql_skipped *)
let covered (f : Tast.file) =
  if not (mentions f) then 0
  else
    let n = ref 0 in
    let visit (e : Tast.expr) =
      match e.e with
      | Tast.App (h, text :: _ :: _) -> (
          match Sql_check.prelude_ml (Sql_check.unwrap h), (Sql_check.unwrap text).e with
          | Some ml, Tast.Lit (Ast.LString _) when Sql_check.query_ctor_ml ml && starts "Nl_rt.Sql.mssql_" ml -> incr n
          | _ -> ())
      | _ -> ()
    in
    List.iter (Infer.iter_expr visit) (Sql_check.roots f);
    !n

(* the literals [covered] counts, each with its span and path (the literal's), in walk order *)
let covered_sites (f : Tast.file) =
  if not (mentions f) then []
  else
    let acc = ref [] in
    let visit (e : Tast.expr) =
      match e.e with
      | Tast.App (h, text :: _ :: _) -> (
          let lit = Sql_check.unwrap text in
          match Sql_check.prelude_ml (Sql_check.unwrap h), lit.e with
          | Some ml, Tast.Lit (Ast.LString _) when Sql_check.query_ctor_ml ml && starts "Nl_rt.Sql.mssql_" ml -> acc := (lit.loc, lit.path) :: !acc
          | _ -> ())
      | _ -> ()
    in
    List.iter (Infer.iter_expr visit) (Sql_check.roots f);
    List.rev !acc

(* ---------- the effect shape (kind 2, 03 §4.10) ---------- *)

module E = Sql_effect

(* every query literal of an expression, in order: (dialect, the literal, its text) *)
let query_lits (body : Tast.expr) =
  let found = ref [] in
  Infer.iter_expr
    (fun (e : Tast.expr) ->
      match e.e with
      | Tast.App (h, text :: _ :: _) -> (
          match Sql_check.prelude_ml (Sql_check.unwrap h), (Sql_check.unwrap text).e with
          | Some ml, Tast.Lit (Ast.LString s) when Sql_check.query_ctor_ml ml -> found := ((if starts "Nl_rt.Sql.mssql_" ml then "mssql" else "pg"), Sql_check.unwrap text, s) :: !found
          | _ -> ())
      | _ -> ())
    body;
  List.rev !found

(* every root of the program with the item that holds it: a fn's body and contracts, a val's body
   (every arm, let and nested item of it), a parameter default (its fn), a test's or property's ([]) *)
let owned_roots (f : Tast.file) =
  let rec defaults mp acc tops =
    List.fold_left
      (fun acc t ->
        match t with
        | Tast.TFn fs ->
            List.fold_left
              (fun acc (fn : Tast.fn) -> List.fold_left (fun acc l -> match l with Tast.POptional (_, Some d) -> (mp @ [ fn.name ], d) :: acc | _ -> acc) acc fn.labels)
              acc fs
        | Tast.TModule { name; body; _ } | Tast.TFunctor { name; body; _ } -> defaults (mp @ [ name ]) acc body
        | _ -> acc)
      acc tops
  in
  List.map (fun ((c : Lint.carrier), e, _) -> (c.cname, e)) (Lint.roots f) @ List.rev (defaults [] [] f.tops)

let file_policy (f : Tast.file) =
  match List.concat_map (fun (i : Tast.import) -> i.ipolicies) f.imports with
  | [] -> None
  | p :: _ -> ( match I.load p with Ok schema -> Some (p, schema) | Error _ -> None)

let contract_rw (policy : I.t) n = List.find_map (fun (c : I.clause) -> match c.c with I.Procedure p when p.pname = proc_name n -> Some (p.preads, p.pwrites) | _ -> None) policy.clauses

let effect_of ?policy dialect text =
  if dialect <> "mssql" then E.empty
  else
    try match policy with Some (p, schema) -> E.of_text ~contract:(contract_rw p) ~schema text | None -> E.of_text ~schema:E.no_schema text
    with _ -> E.empty

(* every query literal at every depth: (the item holding it, dialect, the literal, its effect) *)
let effects (f : Tast.file) =
  let policy = file_policy f in
  List.concat_map (fun (path, body) -> List.map (fun (d, lit, s) -> (path, d, lit, effect_of ?policy d s)) (query_lits body)) (owned_roots f)

(* [w] within the declared sets: a column listed, or "*" *)
let declared_ok sets (w : E.write) =
  let cols = List.concat_map (fun (t, cs) -> if t = w.wtable then cs else []) sets in
  match w.wcols with
  (* a write of no column (an update setting only variables) still needs its table declared *)
  | [] when w.wtable <> "*" -> if List.exists (fun (t, _) -> t = w.wtable) sets then [] else [ "" ]
  | _ -> List.filter (fun c -> not (List.mem "*" cols || List.mem c cols)) (if w.wtable = "*" then [ "*" ] else w.wcols)

let write_text (w : E.write) c = if w.wtable = "*" then Printf.sprintf "any table (%s)" w.op else if c = "" then Printf.sprintf "`%s` (%s)" w.wtable w.op else if c = "*" then Printf.sprintf "`%s` (%s, every column)" w.wtable w.op else Printf.sprintf "`%s.%s`" w.wtable c

(* sql/policy-unbounded-write over every Mssql literal; sql/policy-write-set per query val; both escaped by
   (sql-unchecked shape "reason") *)
let shape_diags (f : Tast.file) =
  match file_policy f with
  | None -> []
  | Some (policy, schema) ->
      let escaped = ref [] in
      List.iter (fun (_, body, kinds) -> if List.mem_assoc "shape" kinds then escaped := Sql_check.escaped_nodes body @ !escaped) (Sql_check.unchecked_items f);
      let acc = ref [] in
      let visit (e : Tast.expr) =
        match e.e with
        | Tast.App (h, text :: _ :: _) when not (List.memq e !escaped) -> (
            match Sql_check.prelude_ml (Sql_check.unwrap h), (Sql_check.unwrap text).e with
            | Some ml, Tast.Lit (Ast.LString s) when Sql_check.query_ctor_ml ml && starts "Nl_rt.Sql.mssql_" ml ->
                let lit = Sql_check.unwrap text in
                let env = new_env ~policy ~schema s in
                List.iter
                  (fun (t, op, (sp : P.span)) ->
                    acc :=
                      Diag.make ~code:"sql/policy-unbounded-write" ~span:lit.loc ~path:lit.path
                        ~fixes:[ hint "add_where: the rows it means, e.g. where T.id = @id and T.account_id = @account_id"; hint "sql_unchecked: (sql-unchecked shape \"reason\") on the val" ]
                        (clip 160 (Printf.sprintf "`%s %s` (line %d) has no where or inner join that ties its target row: it may write every row of %s" op t (line_of env (fst sp)) t))
                      :: !acc)
                  (effect_of ~policy:(policy, schema) "mssql" s).unbounded
            | _ -> ())
        | _ -> ()
      in
      List.iter (Infer.iter_expr visit) (Sql_check.roots f);
      let all = List.exists (fun (c : I.clause) -> c.c = I.Writes_declared_all) policy.clauses in
      List.iter
        (fun (path, d, (lit : Tast.expr), (eff : E.t)) ->
          (* a literal of a fn, of any arm or let of a val, of a nested item, is checked against its holder's
             (writes ..); a test's literal has none *)
          let name = match path with [] -> "(a test)" | _ -> String.concat "." path in
          let decl = List.find_map (fun (c : I.clause) -> match c.c with I.Writes { query; sets } when query = name -> Some sets | _ -> None) policy.clauses in
          let mk msg = Diag.make ~code:"sql/policy-write-set" ~span:lit.loc ~path:lit.path ~fixes:[ hint (Printf.sprintf "declare it: (writes %s (\"TABLE\" \"COLUMN\"+)+)" (clip 40 name)); hint "or change the query" ] (clip 160 msg) in
          (* a written table outside the snapshot fails closed, whatever escape of access applies *)
          if d = "mssql" && not (List.memq lit !escaped) then
            List.iter (fun t -> acc := mk (Printf.sprintf "`%s` writes `%s`: `%s` is no table of the schema snapshot %s" name t t policy.schema) :: !acc) eff.unknown;
          if d = "mssql" && eff.writes <> [] && not (List.memq lit !escaped) then
            match decl with
            | Some sets -> (
                match List.concat_map (fun w -> List.map (write_text w) (declared_ok sets w)) eff.writes with
                | [] -> ()
                | l -> acc := mk (Printf.sprintf "`%s` writes %s, not declared" name (String.concat ", " l)) :: !acc)
            | None when all ->
                acc := mk (Printf.sprintf "`%s` writes %s: (writes-declared all) needs its (writes %s ..)" name (String.concat ", " (List.map (fun w -> write_text w (match w.E.wcols with c :: _ -> c | [] -> "")) eff.writes)) name) :: !acc
            | None -> ())
        (effects f);
      Diag.sort !acc
