(* the T-SQL printer of the scoped tree *)

module T = Sql_build_tree
module B = Sql_build

type tsqltype = Int of [ `I1 | `I2 | `I4 | `I8 ] | Bit | Nvarchar | Varchar | Varbinary
type ctor = Read_query | Write_query | Batch_query
type source_of = [ `Param of string | `Const of string | `Principal of string ]

type printed = {
  case : T.principal;
  text : string;
  ctor : ctor;
  params : (string * tsqltype * source_of) list;
  rows : (string * B.nty) list;
}

let internal fmt = Printf.ksprintf (fun m -> raise (T.Internal m)) fmt
let lc = String.lowercase_ascii

(* at most 128 characters, SQL Server's identifier limit *)
let ident_ok n =
  n <> "" && String.length n <= 128 && (match n.[0] with 'A' .. 'Z' | 'a' .. 'z' | '_' -> true | _ -> false)
  && String.for_all (function 'A' .. 'Z' | 'a' .. 'z' | '0' .. '9' | '_' -> true | _ -> false) n

let bracket n = if ident_ok n then "[" ^ n ^ "]" else internal "the name %S is outside [A-Za-z_][A-Za-z0-9_]*, at most 128 characters" n

let check_bytes s =
  String.iteri (fun i c -> if not (c = '\n' || (c >= ' ' && c <= '~')) then internal "byte %d of a printed text is 0x%02x" i (Char.code c)) s

let tsqltype (t : B.nty) =
  match t.base with
  | "tinyint" -> Int `I1
  | "smallint" -> Int `I2
  | "int" -> Int `I4
  | "bigint" -> Int `I8
  | "bit" -> Bit
  | "nchar" | "nvarchar" -> Nvarchar
  | "char" | "varchar" -> Varchar
  | "binary" | "varbinary" -> Varbinary
  | b -> internal "a parameter of type %s is not supported" b

let sqltype_sexp = function
  | Int w -> Printf.sprintf "(Sql.Int Sql.%s)" (match w with `I1 -> "I1" | `I2 -> "I2" | `I4 -> "I4" | `I8 -> "I8")
  | Bit -> "Sql.Bit"
  | Nvarchar -> "(Sql.Nvarchar None)"
  | Varchar -> "(Sql.Varchar None)"
  | Varbinary -> "(Sql.Varbinary None)"

let type_text = function
  | Int `I1 -> "tinyint"
  | Int `I2 -> "smallint"
  | Int `I4 -> "int"
  | Int `I8 -> "bigint"
  | Bit -> "bit"
  | Nvarchar -> "nvarchar(max)"
  | Varchar -> "varchar(max)"
  | Varbinary -> "varbinary(max)"

let digits s = if s <> "" && String.for_all (fun c -> c >= '0' && c <= '9') s then s else internal "the integer literal %S is not decimal digits" s

(* one text: its case, the spelled aliases, the placeholders and locals it declares; the printer reads only the
   tree *)
type cx = {
  q : T.query;
  taken : string list;  (* lowercased table names of the text: a printer alias is none of them (a source alias t<N> never meets the prefixes o, p, sw, tg) *)
  names : (int, string) Hashtbl.t;  (* a Gen row's spelling *)
  mutable used : string list;  (* lowercased printer aliases of this text *)
  mutable phs : (string * (string * tsqltype * source_of)) list;  (* lowercased name -> declared *)
  mutable locals : string list;  (* lowercased declared locals *)
  mutable target : string;  (* the write target's table, its spelling *)
}

let rec gen cx prefix n =
  let a = if n = 0 then prefix else prefix ^ string_of_int n in
  if List.mem (lc a) cx.taken || List.mem (lc a) cx.used then gen cx prefix (n + 1) else (cx.used <- lc a :: cx.used; a)

(* a placeholder of the text: at most 127 characters after its @, distinct ignoring case, one type each *)
let ph cx name ty (src : source_of) =
  if not (ident_ok name && String.length name < 128) then internal "the placeholder @%s is outside [A-Za-z_][A-Za-z0-9_]*, at most 128 characters with its @" name;
  (match List.assoc_opt (lc name) cx.phs with
   | Some (n, t, s) -> if n <> name || t <> ty || s <> src then internal "@%s is declared twice (as @%s)" name n
   | None -> if List.mem (lc name) cx.locals then internal "@%s is a local and a parameter" name else cx.phs <- (lc name, (name, ty, src)) :: cx.phs);
  "@" ^ name

let local cx name =
  if not (ident_ok name && String.length name < 128) then internal "the local @%s is outside [A-Za-z_][A-Za-z0-9_]*, at most 128 characters with its @" name;
  if List.mem (lc name) cx.locals || List.mem_assoc (lc name) cx.phs then internal "the local @%s is declared twice" name;
  cx.locals <- lc name :: cx.locals;
  "@" ^ name

let use_local cx name = if List.mem (lc name) cx.locals then "@" ^ name else internal "@%s is used before its declare" name
let and_ l = String.concat " and " l

(* ---------- alias spelling: a Gen row is named in the order the scoping is decided (o, p, sw, tg; the batch's
   principal row p) ---------- *)

let spell cx (a : T.alias) =
  match a with
  | T.Gen (r, id) when not (Hashtbl.mem cx.names id) ->
      let prefix, start = match r with T.Owner_parent -> ("o", 1) | T.Login_row -> ("p", 1) | T.Staff_row -> ("sw", 1) | T.Target_row -> ("tg", 1) | T.Principal_row -> ("p", 0) in
      Hashtbl.add cx.names id (gen cx prefix start)
  | T.Gen _ | T.Src _ | T.Target -> ()

let rec n_occ cx (o : T.occ) = spell cx o.a; n_pred cx o.scope
and n_src cx (s : T.source) = n_occ cx s.first; List.iter (fun (j : T.join) -> n_occ cx j.occ; n_pred cx j.auth) s.joins

and n_pred cx (p : T.pred) =
  match p with
  | T.True -> ()
  | T.Cmp (_, x, y) -> n_value cx x; n_value cx y
  | T.Is_null v | T.Not_null v -> n_value cx v
  | T.In (v, l) -> List.iter (n_value cx) (v :: l)
  | T.And l | T.Or l -> List.iter (n_pred cx) l
  | T.Not p -> n_pred cx p
  | T.Exists (s, w) -> n_src cx s; n_pred cx w

and n_value cx (v : T.value) = match v with T.Key_of (o, _, w) -> n_occ cx o; n_pred cx w | _ -> ()

let n_assigns cx l = List.iter (fun (a : T.assign) -> n_value cx a.v) l

let n_stmt cx (s : T.stmt) =
  match s with
  | T.Select { src; where; auth; _ } | T.Count { src; where; auth } -> n_src cx src; n_pred cx where; n_pred cx auth
  | T.Update { target; set; where; ref_checks; auth } -> n_assigns cx set; n_pred cx where; n_occ cx target; n_pred cx ref_checks; n_pred cx auth
  | T.Delete { target; where; auth } -> n_pred cx where; n_occ cx target; n_pred cx auth
  | T.Insert { values; _ } -> n_assigns cx values
  | T.Insert_select { values; src; where; ref_checks; _ } -> n_assigns cx values; n_src cx src; n_pred cx where; n_pred cx ref_checks

let n_body cx (b : T.body) =
  match b with
  | T.Single s -> n_stmt cx s
  | T.Batch { resolve; guard; checks; steps; _ } ->
      (match resolve with T.R_login { row; cond; _ } -> n_occ cx row; n_pred cx cond | T.R_staff { cond } -> n_pred cx cond | T.R_none -> ());
      n_pred cx guard; n_pred cx checks;
      List.iter (fun (_, s) -> n_stmt cx s) steps

let qual cx (a : T.alias) =
  match a with
  | T.Src s -> bracket s
  | T.Target -> bracket cx.target
  | T.Gen (_, id) -> (match Hashtbl.find_opt cx.names id with Some n -> bracket n | None -> internal "query %s: an unnamed scoping row" cx.q.name)

(* ---------- rendering ---------- *)

let cmp = function T.Eq -> "=" | T.Ne -> "<>" | T.Lt -> "<" | T.Le -> "<=" | T.Gt -> ">" | T.Ge -> ">="
let rec conjuncts (p : T.pred) = match p with T.True -> [] | T.And l -> List.concat_map conjuncts l | p -> [ p ]
let mapped f = String.map (fun c -> if c = '-' then '_' else c) f

let principal cx (r : T.pref) =
  match r with
  | T.Login_field (n, ty) | T.Staff_field (n, ty) | T.Minted_key (n, ty) -> ph cx n (tsqltype ty) (`Principal n)
  | T.Target_key ty -> ph cx "target" (tsqltype ty) (`Principal "target")
  | T.Resolved -> use_local cx "principal"

let col_text cx (c : T.column) = qual cx c.owner ^ "." ^ bracket c.cname

let rec value cx (v : T.value) =
  match v with
  | T.Col c -> col_text cx c
  | T.Param p -> ph cx p.placeholder (tsqltype p.pty) (`Param p.pname)
  | T.Const (k, s) -> ph cx k.placeholder (tsqltype k.pty) (`Const s)
  | T.Int i -> digits (Int32.to_string i)
  | T.Null -> "null"
  | T.Now -> "getutcdate()"
  | T.New n -> use_local cx n
  | T.Principal r -> principal cx r
  | T.Key_of (o, c, w) ->
      let x = qual cx o.a in
      let k = col_text cx c in
      let w = List.map (pred cx) (conjuncts w @ conjuncts o.scope) in
      Printf.sprintf "(select %s from %s %s%s)" k (bracket o.t.tname) x (where_ w)

and pred cx (p : T.pred) =
  match p with
  | T.True -> internal "query %s: true inside a predicate" cx.q.name
  | T.Cmp (c, x, y) -> let x = value cx x in let y = value cx y in Printf.sprintf "%s %s %s" x (cmp c) y
  | T.Is_null v -> value cx v ^ " is null"
  | T.Not_null v -> value cx v ^ " is not null"
  | T.In (v, l) -> let v = value cx v in let l = List.map (value cx) l in Printf.sprintf "%s in (%s)" v (String.concat ", " l)
  | T.And _ -> (match conjuncts p with [] -> internal "query %s: an empty and" cx.q.name | l -> "(" ^ and_ (List.map (pred cx) l) ^ ")")
  | T.Or [] -> internal "query %s: an empty or" cx.q.name
  | T.Or l -> "(" ^ String.concat " or " (List.map (pred cx) l) ^ ")"
  | T.Not (T.Exists _ as e) -> "not " ^ pred cx e
  | T.Not ((T.And _ | T.Or _) as e) -> "not " ^ pred cx e
  | T.Not e -> "not (" ^ pred cx e ^ ")"
  | T.Exists (s, w) ->
      let from, first = source cx s in
      let user = List.map (pred cx) (conjuncts w) in
      "exists (select 1 " ^ from ^ where_ (user @ first) ^ ")"

and where_ = function [] -> "" | l -> " where " ^ and_ l

(* the from clause: the first occurrence's scope is returned for the enclosing where; a join's scope and auth go in
   its own on (inner and left alike) *)
and source cx (s : T.source) =
  let occ (o : T.occ) = bracket o.t.tname ^ " " ^ qual cx o.a in
  let head = "from " ^ occ s.first in
  let fs = List.map (pred cx) (conjuncts s.first.scope) in
  let joins =
    List.map
      (fun (j : T.join) ->
        let c1, c2 = j.on in
        let on = col_text cx c1 ^ " = " ^ col_text cx c2 in
        let rest = List.map (pred cx) (conjuncts j.occ.scope @ conjuncts j.auth) in
        Printf.sprintf " %s %s on %s" (match j.kind with T.Inner -> "inner join" | T.Left -> "left join") (occ j.occ) (and_ (on :: rest)))
      s.joins
  in
  (head ^ String.concat "" joins, fs)

let item cx (i : T.item) =
  match i with
  | T.It_col (f, c) -> col_text cx c ^ " as " ^ bracket (mapped f)
  | T.It_int (f, n) -> digits (Int32.to_string n) ^ " as " ^ bracket (mapped f)
  | T.It_max (f, c) -> "max(" ^ col_text cx c ^ ") as " ^ bracket (mapped f)
  | T.It_min (f, c) -> "min(" ^ col_text cx c ^ ") as " ^ bracket (mapped f)

let conj_text cx p = List.map (pred cx) (conjuncts p)
let non_empty cx what = function [] -> internal "query %s: %s with an empty where" cx.q.name what | l -> l

let columns cx (values : T.assign list) =
  let l = List.map (fun (a : T.assign) -> (a.col, value cx a.v)) values in
  (String.concat ", " (List.map (fun (c, _) -> bracket c) l), String.concat ", " (List.map snd l))

let stmt cx (s : T.stmt) =
  match s with
  | T.Select { distinct; src; items; where; auth; order; limit } ->
      let items = List.map (item cx) items in
      let from, fs = source cx src in
      let user = conj_text cx where in
      let w = conj_text cx auth in
      let order = match order with [] -> "" | l -> " order by " ^ String.concat ", " (List.map (fun (d, c) -> col_text cx c ^ (match d with T.Desc -> " desc" | T.Asc -> "")) l) in
      Printf.sprintf "select %s%s%s %s%s%s" (if distinct then "distinct " else "")
        (match limit with Some n -> "top " ^ digits (Int32.to_string n) ^ " " | None -> "")
        (String.concat ", " items) from (where_ (user @ fs @ w)) order
  | T.Count { src; where; auth } ->
      let from, fs = source cx src in
      let user = conj_text cx where in
      let w = conj_text cx auth in
      "select count(*) as [n] " ^ from ^ where_ (user @ fs @ w)
  | T.Update { target; set; where; ref_checks; auth } ->
      cx.target <- target.t.tname;
      let sets = List.map (fun (a : T.assign) -> let v = value cx a.v in bracket a.col ^ " = " ^ v) set in
      let user = conj_text cx where in
      let tc = conj_text cx target.scope in
      let refs = conj_text cx ref_checks in
      let w = conj_text cx auth in
      Printf.sprintf "update %s set %s%s" (bracket target.t.tname) (String.concat ", " sets) (where_ (non_empty cx "update" (user @ tc @ refs @ w)))
  | T.Delete { target; where; auth } ->
      cx.target <- target.t.tname;
      let user = conj_text cx where in
      let tc = conj_text cx target.scope in
      let w = conj_text cx auth in
      Printf.sprintf "delete %s%s" (bracket target.t.tname) (where_ (non_empty cx "delete" (user @ tc @ w)))
  | T.Insert { into; values; _ } ->
      let cols, vals = columns cx values in
      Printf.sprintf "insert into %s (%s) values (%s)" (bracket into.tname) cols vals
  | T.Insert_select { into; values; src; where; ref_checks } ->
      let cols, vals = columns cx values in
      let from, fs = source cx src in
      let user = conj_text cx where in
      let refs = conj_text cx ref_checks in
      Printf.sprintf "insert into %s (%s) select %s %s%s" (bracket into.tname) cols vals from (where_ (user @ fs @ refs))

(* the principal resolved into a local, then if, begin, one statement per line, the returned id, end *)
let batch cx resolve key_ty guard checks steps returned =
  let ty () = match key_ty with Some k -> type_text (tsqltype k) | None -> internal "query %s: a resolved principal without a type" cx.q.name in
  let prologue =
    match (resolve : T.resolve) with
    | T.R_login { row; key; cond } ->
        let p = qual cx row.a in
        let k = col_text cx key in
        let body = and_ (conj_text cx cond) in
        let d = local cx "principal" in
        [ Printf.sprintf "declare %s %s = (select %s from %s %s where %s);" d (ty ()) k (bracket row.t.tname) p body ]
    | T.R_staff { cond } ->
        let w = and_ (conj_text cx cond) in
        let t = match key_ty with Some k -> ph cx "target" (tsqltype k) (`Principal "target") | None -> internal "query %s: no target type" cx.q.name in
        let d = local cx "principal" in
        [ Printf.sprintf "declare %s %s = case when %s then %s end;" d (ty ()) w t ]
    | T.R_none -> []
  in
  let cond = conj_text cx guard @ conj_text cx checks in
  let n = List.length steps in
  let local_of i name = match name with Some s -> s | None -> if n = 1 then "_new" else "_new" ^ string_of_int (i + 1) in
  (* with no returned identity the batch reports the rows each step affected: an int count local per step,
     declared before the if, set from @@rowcount right after its step (nothing between), and one select of them as
     the last statement inside the guarded block, so a skipped batch returns no row *)
  let counted = returned = None in
  let cname i = Printf.sprintf "_c%d" (i + 1) in
  let decls = if counted then List.mapi (fun i _ -> Printf.sprintf "declare %s int;" (local cx (cname i))) steps else [] in
  let body =
    List.concat
      (List.mapi
         (fun i (name, (s : T.stmt)) ->
           let line = stmt cx s ^ ";" in
           let count = if counted then [ Printf.sprintf "set %s = @@rowcount;" (use_local cx (cname i)) ] else [] in
           match s with
           | T.Insert { returning = Some (c, ty); _ } ->
               let ty = match tsqltype ty with Int _ as t -> type_text t | _ -> internal "query %s: returning %s is no integer identity" cx.q.name c in
               let d = local cx (local_of i name) in
               (line :: count) @ [ Printf.sprintf "declare %s %s = scope_identity();" d ty ]
           | _ -> line :: count)
         steps)
  in
  let body =
    body
    @ match returned with
      | Some i -> (
          match List.nth_opt steps i with
          | Some (name, T.Insert { returning = Some (c, _); _ }) -> [ Printf.sprintf "select %s as %s;" (use_local cx (local_of i name)) (bracket c) ]
          | _ -> internal "query %s: the returned step has no identity" cx.q.name)
      | None ->
          [ "select " ^ String.concat ", " (List.mapi (fun i _ -> Printf.sprintf "%s as %s" (use_local cx (cname i)) (bracket (Printf.sprintf "c%d" (i + 1)))) steps) ^ ";" ]
  in
  match cond with
  | [] -> String.concat "\n" (prologue @ decls @ body)
  | cond -> String.concat "\n" (prologue @ decls @ [ "if " ^ and_ cond; "begin" ] @ body @ [ "end;" ])

(* the declared placeholders in order of first appearance in the text; every @name is declared or a local *)
let params_in_order cx text =
  let n = String.length text in
  let is_c c = match c with 'A' .. 'Z' | 'a' .. 'z' | '0' .. '9' | '_' -> true | _ -> false in
  let rec go i acc =
    if i >= n then List.rev acc
    else if i + 10 <= n && String.sub text i 10 = "@@rowcount" then go (i + 10) acc (* the one system value a text holds *)
    else if text.[i] = '@' then (
      let j = ref (i + 1) in
      while !j < n && is_c text.[!j] do incr j done;
      let name = String.sub text (i + 1) (!j - i - 1) in
      match List.assoc_opt (lc name) cx.phs with
      | Some (_, ty, src) -> go !j (if List.exists (fun (x, _, _) -> x = name) acc then acc else (name, ty, src) :: acc)
      | None -> if List.mem (lc name) cx.locals then go !j acc else internal "query %s: @%s is neither declared nor a local" cx.q.name name)
    else go (i + 1) acc
  in
  let l = go 0 [] in
  if List.length l <> List.length cx.phs then internal "query %s: a declared placeholder is not in the text" cx.q.name;
  l

let print_texts (q : T.query) =
  List.map
    (fun (case, (b : T.body)) ->
      let taken = List.map lc (T.tables b) in
      let cx = { q; taken; names = Hashtbl.create 8; used = []; phs = []; locals = []; target = "" } in
      n_body cx b;
      let text, ctor =
        match b with
        | T.Single ((T.Select _ | T.Count _) as s) -> (stmt cx s, Read_query)
        | T.Single ((T.Update _ | T.Delete _) as s) -> (stmt cx s, Write_query)
        | T.Single (T.Insert _ | T.Insert_select _) -> internal "query %s: an insert outside a batch" q.name
        | T.Batch { resolve; key_ty; guard; checks; steps; returned } -> (batch cx resolve key_ty guard checks steps returned, Batch_query)
      in
      check_bytes text;
      let rows =
        match b with
        | T.Batch { returned = None; steps; _ } -> List.mapi (fun i _ -> (Printf.sprintf "c%d" (i + 1), { Sql_build.family = Integer; base = "int"; nullable = false })) steps
        | T.Batch { returned = Some _; _ } | T.Single _ -> q.row
      in
      { case; text; ctor; params = params_in_order cx text; rows })
    q.texts

let print (q : T.query) =
  (match T.scoped_ok q with Ok () -> () | Error m -> internal "query %s: the tree breaks its scoping invariant: %s" q.name m);
  print_texts q
