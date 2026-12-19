(* the scoped tree and [lower], its only maker; [scoped_ok], its invariant *)

module B = Sql_build

type nty = B.nty
type scoped = Tenant of string | Owned of (string * string * table) list | Global | Global_read of string list
and table = { tname : string; cls : scoped }

type role = Owner_parent | Login_row | Staff_row | Target_row | Principal_row
type alias = Src of string | Gen of role * int | Target
type column = { owner : alias; cname : string; ty : nty }
type param = { pname : string; placeholder : string; pty : nty }
type principal = P_login | P_staff_as | P_minted | P_none
type pref = Login_field of string * nty | Staff_field of string * nty | Target_key of nty | Minted_key of string * nty | Resolved
type cmp = Eq | Ne | Lt | Le | Gt | Ge

type value =
  | Col of column
  | Param of param
  | Const of param * string
  | Int of int32
  | Null
  | Now
  | New of string
  | Principal of pref
  | Key_of of occ * column * pred

and pred =
  | True
  | Cmp of cmp * value * value
  | Is_null of value
  | Not_null of value
  | In of value * value list
  | And of pred list
  | Or of pred list
  | Not of pred
  | Exists of source * pred

and source = { first : occ; joins : join list }
and join = { kind : join_kind; occ : occ; on : column * column; auth : pred }
and join_kind = Inner | Left
and occ = { a : alias; t : table; scope : pred }

type item = It_col of string * column | It_int of string * int32 | It_max of string * column | It_min of string * column
type dir = Asc | Desc
type assign = { col : string; v : value; refs : (string * table) option }

type stmt =
  | Select of { distinct : bool; src : source; items : item list; where : pred; auth : pred; order : (dir * column) list; limit : int32 option }
  | Count of { src : source; where : pred; auth : pred }
  | Update of { target : occ; set : assign list; where : pred; ref_checks : pred; auth : pred }
  | Delete of { target : occ; where : pred; auth : pred }
  | Insert of { into : table; values : assign list; returning : (string * nty) option }
  | Insert_select of { into : table; values : assign list; src : source; where : pred; ref_checks : pred }

type resolve = R_none | R_login of { row : occ; key : column; cond : pred } | R_staff of { cond : pred }

type body =
  | Single of stmt
  | Batch of { resolve : resolve; key_ty : nty option; guard : pred; checks : pred; steps : (string option * stmt) list; returned : int option }

type query = { name : string; texts : (principal * body) list; params : param list; consts : (param * string) list; row : (string * nty) list; side : B.pside }

exception Internal of string

let ice fmt = Printf.ksprintf (fun m -> raise (Internal m)) fmt
let conj l = match List.filter (fun p -> p <> True) l with [] -> True | [ p ] -> p | l -> And l
let rec conjuncts = function True -> [] | And l -> List.concat_map conjuncts l | p -> [ p ]

let rec table_of (t : B.table) =
  { tname = t.tname;
    cls =
      (match t.cls with
       | B.Tenant o -> Tenant o
       | B.Owned l -> Owned (List.map (fun (v, k, p) -> (v, k, table_of p)) l)
       | B.Global -> Global
       | B.Global_read l -> Global_read l) }

let rec table_names (t : table) = t.tname :: (match t.cls with Owned l -> List.concat_map (fun (_, _, p) -> table_names p) l | _ -> [])

(* the table names of the surface tree, owned-chain parents and ref-check parents included *)
let rec b_tables (s : B.stmt) =
  let tb (t : B.table) = table_names (table_of t) in
  let rec src (s : B.source) = tb (snd s.first) @ List.concat_map (fun (j : B.join) -> tb j.jtable) s.joins
  and pred = function
    | B.And l | B.Or l -> List.concat_map pred l
    | B.Not p -> pred p
    | B.Exists (s, p) -> src s @ Option.fold ~none:[] ~some:pred p
    | B.Cmp _ | B.Is_null _ | B.Not_null _ | B.In _ -> []
  and opt p = Option.fold ~none:[] ~some:pred p in
  let written l = List.concat_map (fun (_, _, fk) -> match fk with Some (_, p) -> tb p | None -> []) l in
  match s with
  | B.Select { src = s; where; _ } | B.Count { src = s; where } -> src s @ opt where
  | B.Insert { target; values; _ } -> tb target @ written values
  | B.Insert_select { target; values; src = s; where; _ } -> tb target @ written values @ src s @ opt where
  | B.Update { target; set; where; _ } -> tb target @ written set @ opt where
  | B.Delete { target; where; _ } -> tb target @ opt where
  | B.Steps { guard; steps } -> opt guard @ List.concat_map (fun (_, s) -> b_tables s) steps

(* one text's lowering: its case, whether a batch resolved the principal, and the counters *)
type cx = {
  qname : string;
  taken : string list;
  case : principal;
  side : B.pside;
  mutable batch : bool;
  mutable na : int;
  mutable nk : int;
  mutable ng : int;
  mutable consts : (param * string) list;
  ps : (string * string * nty) list;
}

(* t0, t1, .. in lowering order, never a table name of the query (ignoring case) *)
let rec fresh cx =
  let n = "t" ^ string_of_int cx.na in
  cx.na <- cx.na + 1;
  if List.mem (String.lowercase_ascii n) cx.taken then fresh cx else Src n

let gen cx role = cx.ng <- cx.ng + 1; Gen (role, cx.ng)

(* ---------- the scoping data, per case ---------- *)

let login cx = match cx.side.login with Some l -> l | None -> ice "query %s: a login form without a login clause" cx.qname
let key_ty cx = match cx.side.key with Some k -> k | None -> ice "query %s: no principal key type" cx.qname
let int_ty = { B.family = B.Integer; base = "int"; nullable = false }

(* a principal row of the login table: its class does not scope it, its role does *)
let login_occ cx role = let l = login cx in { a = gen cx role; t = { tname = l.ltable; cls = Global }; scope = True }
let lcol a (c, ty) = Col { owner = a; cname = c; ty }

(* the login row's own conditions on alias x: every match, then every require *)
let login_body cx x =
  let l = login cx in
  List.map (fun (c, p, ty) -> Cmp (Eq, lcol x (c, ty), Principal (Login_field (p, ty)))) l.lmatch
  @ List.map (fun (c, n) -> Cmp (Eq, lcol x (c, int_ty), Int n)) l.lreq

let login_key cx x = let l = login cx in { owner = x; cname = l.lkey; ty = l.lkey_ty }

let scalar_login cx =
  let o = login_occ cx Login_row in
  Key_of (o, login_key cx o.a, conj (login_body cx o.a))

(* the login row of an authenticated statement whose first source or target is unscoped *)
let login_witness cx = let o = login_occ cx Login_row in Exists ({ first = o; joins = [] }, conj (login_body cx o.a))

(* the staff witness and the active target *)
let witness cx =
  let l = login cx in
  let sw = login_occ cx Staff_row in
  let staff = List.map (fun (c, p, ty) -> Cmp (Eq, lcol sw.a (c, ty), Principal (Staff_field (p, ty)))) cx.side.staff in
  let w = Exists ({ first = sw; joins = [] }, conj (login_body cx sw.a @ staff)) in
  let tg = login_occ cx Target_row in
  let t =
    Exists ({ first = tg; joins = [] }, conj (Cmp (Eq, Col (login_key cx tg.a), Principal (Target_key (key_ty cx))) :: List.map (fun (c, n) -> Cmp (Eq, lcol tg.a (c, int_ty), Int n)) l.lreq))
  in
  And [ w; t ]

let minted cx = match cx.side.minted with Some m -> Principal (Minted_key (m, key_ty cx)) | None -> ice "query %s: no principal clause" cx.qname

(* the principal's key as a value of this context *)
let key_value cx =
  match cx.case, cx.batch with
  | (P_login | P_staff_as), true -> Principal Resolved
  | P_login, false -> scalar_login cx
  | P_staff_as, false -> Principal (Target_key (key_ty cx))
  | P_minted, _ -> minted cx
  | P_none, _ -> ice "query %s: a principal value without a principal" cx.qname

let login_id cx = match cx.case with P_staff_as -> Principal (Target_key (key_ty cx)) | _ -> key_value cx

(* the only maker of an occ; its scope from the table's class, in this case *)
let rec occurrence cx (t : table) a =
  let scope =
    match t.cls with
    | Tenant oc -> (
        let col = Col { owner = a; cname = oc; ty = key_ty cx } in
        match cx.case, cx.batch with
        | P_login, false ->
            let o = login_occ cx Login_row in
            Exists ({ first = o; joins = [] }, conj (Cmp (Eq, Col (login_key cx o.a), col) :: login_body cx o.a))
        | P_none, _ -> ice "query %s: table %s is tenant without a principal" cx.qname t.tname
        | _ -> Cmp (Eq, col, key_value cx))
    | Owned vias ->
        conj
          (List.map
             (fun (v, pk, (p : table)) ->
               let o = occurrence cx p (gen cx Owner_parent) in
               Exists ({ first = o; joins = [] }, Cmp (Eq, Col { owner = o.a; cname = pk; ty = key_ty cx }, Col { owner = a; cname = v; ty = key_ty cx })))
             vias)
    | Global | Global_read _ -> True
  in
  { a; t; scope }

let scoped_table (t : table) = match t.cls with Tenant _ | Owned _ -> true | Global | Global_read _ -> false

(* what authenticates a single statement: Staff-as always the witness pair; under a principal, a statement
   whose first source or target is unscoped carries the login row or the minted not-null *)
let auth cx (t : table) =
  match cx.case, cx.batch with
  | _, true | P_none, _ -> True
  | P_staff_as, false -> witness cx
  | _ when scoped_table t -> True
  | P_login, false -> login_witness cx
  | P_minted, false -> Not_null (minted cx)

let join_auth cx = if cx.case = P_staff_as && not cx.batch then witness cx else True

(* ---------- lowering ---------- *)

let look cx env a = match List.assoc_opt a env with Some x -> x | None -> ice "query %s: alias %s out of scope" cx.qname a
let col cx env (c : B.col) = { owner = look cx env c.alias; cname = c.cname; ty = c.cty }
let cmp = function B.Eq -> Eq | B.Ne -> Ne | B.Lt -> Lt | B.Le -> Le | B.Gt -> Gt | B.Ge -> Ge

let value cx env = function
  | B.Col c -> Col (col cx env c)
  | B.Param ph -> (
      match List.find_opt (fun (_, p, _) -> p = ph) cx.ps with
      | Some (n, p, ty) -> Param { pname = n; placeholder = p; pty = ty }
      | None -> ice "query %s: @%s is no parameter" cx.qname ph)
  | B.Text (s, ty) ->
      cx.nk <- cx.nk + 1;
      let k = { pname = ""; placeholder = "k" ^ string_of_int cx.nk; pty = ty } in
      cx.consts <- (k, s) :: cx.consts;
      Const (k, s)
  | B.Int i -> Int i
  | B.Null -> Null
  | B.Now -> Now
  | B.New n -> New n
  | B.Login_id -> login_id cx

let rec pred cx env = function
  | B.Cmp (c, x, y) -> let x = value cx env x in Cmp (cmp c, x, value cx env y)
  | B.Is_null v -> Is_null (value cx env v)
  | B.Not_null v -> Not_null (value cx env v)
  | B.In (v, l) -> let v = value cx env v in In (v, List.map (value cx env) l)
  | B.And l -> And (List.map (pred cx env) l)
  | B.Or l -> Or (List.map (pred cx env) l)
  | B.Not p -> Not (pred cx env p)
  | B.Exists (s, p) -> let s, env = source cx env s in Exists (s, opt cx env p)

and opt cx env = function Some p -> pred cx env p | None -> True

and source cx env (s : B.source) =
  let a = fresh cx in
  let env = (fst s.first, a) :: env in
  let first = occurrence cx (table_of (snd s.first)) a in
  let env, joins =
    List.fold_left
      (fun (env, acc) (j : B.join) ->
        let a = fresh cx in
        let env = (j.jalias, a) :: env in
        let occ = occurrence cx (table_of j.jtable) a in
        let on = (col cx env (fst j.on), col cx env (snd j.on)) in
        (env, { kind = (match j.kind with `Inner -> Inner | `Left -> Left); occ; on; auth = join_auth cx } :: acc))
      (env, []) s.joins
  in
  ({ first; joins = List.rev joins }, env)

(* a (param ..) or (text ..) into a foreign key of a tenant or owned parent: the parent row by its key, scoped;
   [is null or] for a parameter into a nullable column *)
let ref_checks cx (l : ((B.col * value) * (string * B.table) option) list) =
  let one (((c : B.col), v), fk) =
    match fk, v with
    | Some (key, parent), (Param _ | Const _) ->
        let a = fresh cx in
        let ex = Exists ({ first = occurrence cx (table_of parent) a; joins = [] }, Cmp (Eq, Col { owner = a; cname = key; ty = { c.cty with nullable = false } }, v)) in
        Some (match v with Param _ when c.cty.nullable -> Or [ Is_null v; ex ] | _ -> ex)
    | _ -> None
  in
  conj (List.filter_map one l)

let written cx env (l : B.written list) = List.map (fun ((c : B.col), v, fk) -> ((c, value cx env v), fk)) l
let assigns l = List.map (fun (((c : B.col), v), fk) -> { col = c.cname; v; refs = Option.map (fun (k, p) -> (k, table_of p)) fk }) l
let fill cx (t : table) = match t.cls with Tenant o -> [ { col = o; v = key_value cx; refs = None } ] | _ -> []

(* the target of an update or delete: its owner conjunct, or the own-row tie (then its scope unless the tie is it) *)
let target_occ cx (t : table) own_row =
  if not own_row then occurrence cx t Target
  else
    let l = login cx in
    let k = match cx.case with P_staff_as when not cx.batch -> Principal (Target_key (key_ty cx)) | _ -> key_value cx in
    let tie = Cmp (Eq, Col { owner = Target; cname = l.lkey; ty = l.lkey_ty }, k) in
    let same = String.lowercase_ascii t.tname = String.lowercase_ascii l.ltable && (match t.cls with Tenant oc -> String.lowercase_ascii oc = String.lowercase_ascii l.lkey | _ -> false) in
    if same then { a = Target; t; scope = tie } else { a = Target; t; scope = conj [ tie; (occurrence cx t Target).scope ] }

(* a statement and the ref checks a batch decides before its writes (an insert's) *)
let stmt cx (s : B.stmt) : stmt * pred =
  match s with
  | B.Select { distinct; src; items; where; order; limit } ->
      let src, env = source cx [] src in
      let item (i : B.item) =
        match i.expr with
        | B.E_col c -> It_col (i.field, col cx env c)
        | B.E_int n -> It_int (i.field, n)
        | B.E_max c -> It_max (i.field, col cx env c)
        | B.E_min c -> It_min (i.field, col cx env c)
      in
      let items = List.map item items in
      let where = opt cx env where in
      let order = List.map (fun (d, c) -> ((match d with B.Asc -> Asc | B.Desc -> Desc), col cx env c)) order in
      (Select { distinct; src; items; where; auth = auth cx src.first.t; order; limit }, True)
  | B.Count { src; where } ->
      let src, env = source cx [] src in
      let where = opt cx env where in
      (Count { src; where; auth = auth cx src.first.t }, True)
  | B.Insert { alias; target; values; returning } ->
      let t = table_of target in
      (* an insert's values never name its own row (the validator refuses it); no binding, so
         one that did is Internal here, never a stale target alias at print time *)
      ignore alias;
      let w = written cx [] values in
      let checks = ref_checks cx w in
      (Insert { into = t; values = fill cx t @ assigns w; returning = Option.map (fun (c : B.col) -> (c.cname, c.cty)) returning }, checks)
  | B.Insert_select { alias; target; values; src; where } ->
      let t = table_of target in
      let src, env = source cx [] src in
      ignore alias;
      let w = written cx env values in
      let where = opt cx env where in
      (Insert_select { into = t; values = fill cx t @ assigns w; src; where; ref_checks = ref_checks cx w }, True)
  | B.Update { alias; target; set; where; own_row } ->
      let t = table_of target in
      let env = [ (alias, Target) ] in
      let w = written cx env set in
      let where = opt cx env where in
      let target = target_occ cx t own_row in
      (Update { target; set = assigns w; where; ref_checks = ref_checks cx w; auth = auth cx t }, True)
  | B.Delete { alias; target; where; own_row } ->
      let t = table_of target in
      let where = opt cx [ (alias, Target) ] where in
      (Delete { target = target_occ cx t own_row; where; auth = auth cx t }, True)
  | B.Steps _ -> ice "query %s: steps inside a statement" cx.qname

(* a batch (every insert is one): resolve the principal, guard on it, the steps, the returned identity *)
let batch cx guard (steps : (string option * B.stmt) list) =
  cx.batch <- true;
  let resolve =
    match cx.case with
    | P_login -> let row = login_occ cx Principal_row in R_login { row; key = login_key cx row.a; cond = conj (login_body cx row.a) }
    | P_staff_as -> R_staff { cond = witness cx }
    | P_minted | P_none -> R_none
  in
  let principal = match cx.case with P_login | P_staff_as -> [ Not_null (Principal Resolved) ] | P_minted -> [ Not_null (minted cx) ] | P_none -> [] in
  let guard = opt cx [] guard in
  let steps, checks =
    List.split
      (List.mapi
         (fun i (n, s) ->
           (match s with B.Steps _ | B.Select _ | B.Count _ -> ice "query %s: step %d is no write" cx.qname (i + 1) | _ -> ());
           let s, c = stmt cx s in
           ((n, s), c))
         steps)
  in
  let returned = List.fold_left (fun acc (i, (_, s)) -> match s with Insert { returning = Some _; _ } -> Some i | _ -> acc) None (List.mapi (fun i s -> (i, s)) steps) in
  Batch { resolve; key_ty = (match cx.case with P_none -> None | _ -> Some (key_ty cx)); guard = conj (principal @ conjuncts guard); checks = conj (List.concat_map conjuncts checks); steps; returned }

let body cx (s : B.stmt) =
  match s with
  | B.Insert _ -> batch cx None [ (None, s) ]
  | B.Steps { guard; steps } -> batch cx guard steps
  | _ -> Single (fst (stmt cx s))

(* ---------- the invariant ---------- *)

let is_principal = function Principal _ | Key_of _ -> true | _ -> false
let col_is a c = function Col x -> x.owner = a && String.lowercase_ascii x.cname = String.lowercase_ascii c | _ -> false
let eq_of f g = function Cmp (Eq, x, y) -> (f x && g y) || (f y && g x) | _ -> false
let gen_role = function Gen (r, _) -> Some r | Src _ | Target -> None
let principal_row a = match gen_role a with Some (Login_row | Staff_row | Target_row | Principal_row) -> true | _ -> false

(* the invariant states content, from the policy's principal side alone (never from [lower]'s helpers):
   the login body of a row x, every match against its Login_field and every require *)
let lc = String.lowercase_ascii
let side_body (side : B.pside) x =
  match side.login with
  | None -> []
  | Some l ->
      List.map (fun (c, p, ty) -> Cmp (Eq, Col { owner = x; cname = c; ty }, Principal (Login_field (p, ty)))) l.lmatch
      @ List.map (fun (c, n) -> Cmp (Eq, Col { owner = x; cname = c; ty = int_ty }, Int n)) l.lreq

let has_all w l = let cs = conjuncts w in List.for_all (fun p -> List.mem p cs) l

(* a row of the login table in [role], with no scope of its own *)
let login_row (side : B.pside) role (o : occ) =
  gen_role o.a = Some role && o.scope = True && match side.login with Some l -> lc o.t.tname = lc l.ltable | None -> false

let login_key_is (side : B.pside) a = match side.login with Some l -> col_is a l.lkey | None -> fun _ -> false

(* a login row's exists carrying the whole login body (credentials and requires) *)
let login_exists side = function
  | Exists ({ first; joins = [] }, w) -> login_row side Login_row first && has_all w (side_body side first.a)
  | _ -> false

(* the staff row with the login body and every staff match; the target row by its key, with every require *)
let staff_exists (side : B.pside) = function
  | Exists ({ first; joins = [] }, w) ->
      side.staff <> [] && login_row side Staff_row first
      && has_all w (side_body side first.a @ List.map (fun (c, ph, ty) -> Cmp (Eq, Col { owner = first.a; cname = c; ty }, Principal (Staff_field (ph, ty)))) side.staff)
  | _ -> false

let target_exists (side : B.pside) = function
  | Exists ({ first; joins = [] }, w) -> (
      login_row side Target_row first
      && List.exists (eq_of (login_key_is side first.a) (function Principal (Target_key _) -> true | _ -> false)) (conjuncts w)
      && match side.login with Some l -> has_all w (List.map (fun (c, n) -> Cmp (Eq, Col { owner = first.a; cname = c; ty = int_ty }, Int n)) l.lreq) | None -> false)
  | _ -> false

let witness_ok (side : B.pside) p =
  let cs = conjuncts p in
  side.staff <> [] && List.exists (staff_exists side) cs && List.exists (target_exists side) cs

(* the principal value of this case: the resolved local in a batch; alone, Login's scalar login row (with its body),
   Staff-as's target key, the minted key of the policy's principal clause *)
let principal_ok (side : B.pside) case batch v =
  match case, batch, v with
  | (P_login | P_staff_as), true, Principal Resolved -> true
  | P_login, false, Key_of (o, k, w) -> login_row side Login_row o && login_key_is side o.a (Col k) && has_all w (side_body side o.a)
  | P_staff_as, false, Principal (Target_key _) -> true
  | P_minted, _, Principal (Minted_key (m, _)) -> side.minted = Some m
  | _ -> false

(* a tenant occurrence a's owner column oc: compared with this case's principal value, or (Login, a single
   statement) tied by the login key to a login row's exists carrying the login body *)
let tenant_tied side case batch a oc cs =
  List.exists
    (fun p ->
      eq_of (col_is a oc) (principal_ok side case batch) p
      ||
      match p with
      | Exists ({ first; _ }, w) when case = P_login && not batch && login_exists side p ->
          List.exists (eq_of (login_key_is side first.a) (col_is a oc)) (conjuncts w)
      | _ -> false)
    cs

(* a generated principal role is trusted only on the login table with no scope of its own; where it may
   stand and what its where must carry is checked where it stands ([scoped_ok]: an exists of its role's
   content, a scalar login row, the batch's resolve), never from the label alone *)
let occ_tied side case batch (o : occ) =
  match gen_role o.a with
  | Some ((Login_row | Staff_row | Target_row | Principal_row) as r) -> login_row side r o
  | Some Owner_parent | None -> (
  match o.t.cls with
  | Tenant oc -> tenant_tied side case batch o.a oc (conjuncts o.scope)
  | Owned vias ->
      List.for_all
        (fun (v, pk, (p : table)) ->
          List.exists
            (function
              | Exists ({ first; _ }, w) -> first.t.tname = p.tname && List.exists (eq_of (col_is first.a pk) (col_is o.a v)) (conjuncts w)
              | _ -> false)
            (conjuncts o.scope))
        vias
  | Global | Global_read _ -> true)

(* what authenticates a statement of this case: the login row's exists (Login), the minted key not null
   (Minted), the witness pair (Staff-as) *)
let authenticated side case a =
  match case with
  | P_login -> List.exists (login_exists side) (conjuncts a)
  | P_minted -> List.exists (function Not_null v -> principal_ok side P_minted false v | _ -> false) (conjuncts a)
  | P_staff_as -> witness_ok side a
  | P_none -> true

(* a written Param or Const into a foreign key of a scoped parent: the checks hold an exists over the parent row with
   that key, alone or as one branch of an or (as in a `key is null or exists ..` check) *)
let ref_ok checks (a : assign) =
  match a.refs, a.v with
  | Some (k, (p : table)), (Param _ | Const _) ->
      let ex = function Exists ({ first; _ }, w) -> first.t.tname = p.tname && List.exists (eq_of (col_is first.a k) (fun x -> x = a.v)) (conjuncts w) | _ -> false in
      List.exists (fun c -> ex c || match c with Or l -> List.exists ex l | _ -> false) (conjuncts checks)
  | _ -> true

exception Bad of string

let scoped_ok (q : query) =
  let side = q.side in
  let bad fmt = Printf.ksprintf (fun m -> raise (Bad m)) fmt in
  let check case b =
    let batch = match b with Single _ -> false | Batch _ -> true in
    let staff_single = case = P_staff_as && not batch in
    let rec occ (o : occ) = if not (occ_tied side case batch o) then bad "%s: occurrence of %s has no owner conjunct of this case" q.name o.t.tname; pred o.scope
    (* a principal-role occurrence stands only as an exists' one source (or a scalar login row, the resolve) *)
    and free (o : occ) = if principal_row o.a then bad "%s: a principal row of %s outside its exists" q.name o.t.tname; occ o
    and src ?(in_exists = false) (s : source) =
      if in_exists then occ s.first else free s.first;
      List.iter (fun j -> free j.occ; pred j.auth; if staff_single && not (witness_ok side j.auth) then bad "%s: a join of %s without the witness pair" q.name j.occ.t.tname) s.joins
    and pred = function
      | True -> ()
      | Cmp (_, x, y) -> value x; value y
      | Is_null v | Not_null v -> value v
      | In (v, l) -> List.iter value (v :: l)
      | And l | Or l -> List.iter pred l
      | Not p -> pred p
      | Exists (s, w) as p ->
          (* a login row's exists carries the login body wherever it stands; so does every principal role's
             exists carry its role's content (a Principal_row is the batch resolve's alone) *)
          (match gen_role s.first.a with
           | Some Login_row -> if not (login_exists side p) then bad "%s: a login row without its credentials and requires" q.name
           | Some Staff_row -> if not (staff_exists side p) then bad "%s: a staff row without the login body and the staff match" q.name
           | Some Target_row -> if not (target_exists side p) then bad "%s: a target row without its key tie and requires" q.name
           | Some Principal_row -> bad "%s: a resolve row inside an exists" q.name
           | Some Owner_parent | None -> ());
          src ~in_exists:true s; pred w
    and value = function
      | Key_of (o, _, w) as v ->
          if not (principal_ok side P_login false v) then bad "%s: a scalar login row without its credentials and requires" q.name;
          occ o; pred w
      | _ -> ()
    in
    let stmt_auth (t : table) a =
      if staff_single && not (witness_ok side a) then bad "%s: a statement without the witness pair" q.name;
      if case <> P_none && (not batch) && (not (scoped_table t)) && not (authenticated side case a) then
        bad "%s: a statement over %s is not authenticated" q.name t.tname;
      pred a
    in
    let insert checks (t : table) (vs : assign list) =
      (match t.cls with
       | Tenant oc -> (
           match List.find_opt (fun a -> lc a.col = lc oc) vs with
           | Some { v; _ } when principal_ok side case batch v -> ()
           | _ -> bad "%s: insert into %s without this case's owner value" q.name t.tname)
       | Owned _ | Global | Global_read _ -> ());
      List.iter (fun a -> if not (ref_ok checks a) then bad "%s: %s.%s written without its ref check" q.name t.tname a.col) vs
    in
    let stmt checks = function
      | Select { src = s; where; auth; items = _; _ } -> src s; pred where; stmt_auth s.first.t auth
      | Count { src = s; where; auth } -> src s; pred where; stmt_auth s.first.t auth
      | Update { target; set; where; ref_checks; auth } ->
          free target; pred where; pred ref_checks; stmt_auth target.t auth;
          List.iter (fun a -> if not (ref_ok ref_checks a) then bad "%s: %s.%s written without its ref check" q.name target.t.tname a.col) set
      | Delete { target; where; auth } -> free target; pred where; stmt_auth target.t auth
      | Insert { into; values; _ } -> insert checks into values
      | Insert_select { into; values; src = s; where; ref_checks } -> src s; pred where; pred ref_checks; insert ref_checks into values
    in
    match b with
    | Single (Insert _ | Insert_select _) -> bad "%s: an insert outside a batch" q.name
    | Single s -> stmt True s
    | Batch { resolve; guard; checks; steps; _ } ->
        let gs = conjuncts guard in
        (match case, resolve with
         | P_login, R_login { row; key; cond } ->
             if not (login_row side Principal_row row && login_key_is side row.a (Col key) && has_all cond (side_body side row.a)) then
               bad "%s: the batch resolves its principal without the login row's key, credentials and requires" q.name;
             occ row; pred cond
         | P_staff_as, R_staff { cond } -> if not (witness_ok side cond) then bad "%s: the staff resolve lacks the witness pair" q.name; pred cond
         | (P_minted | P_none), R_none -> ()
         | _ -> bad "%s: the batch does not resolve its principal" q.name);
        (match case with
         | P_login | P_staff_as -> if not (List.mem (Not_null (Principal Resolved)) gs) then bad "%s: the batch does not guard on its principal" q.name
         | P_minted -> if not (List.exists (function Not_null v -> principal_ok side P_minted true v | _ -> false) gs) then bad "%s: the batch does not guard on its principal" q.name
         | P_none -> ());
        List.iter pred gs; pred checks;
        List.iter (fun (_, s) -> stmt checks s) steps
  in
  match List.iter (fun (c, b) -> check c b) q.texts with () -> Ok () | exception Bad m -> Error m

(* ---------- the query ---------- *)

let returned_row = function
  | Batch { returned = Some i; steps; _ } -> (match snd (List.nth steps i) with Insert { returning = Some r; _ } -> [ r ] | _ -> [])
  | Batch _ | Single _ -> []

let lower (c : B.checked) =
  let s = B.stmt c in
  let side = match B.principal c with Some s -> s | None -> { B.login = None; staff = []; minted = None; key = None } in
  let cases =
    match B.principal c with
    | None -> [ P_none ]
    | Some p -> (
        match (if p.login <> None then [ P_login ] else []) @ (if p.staff <> [] then [ P_staff_as ] else []) @ if p.minted <> None then [ P_minted ] else [] with
        | [] -> ice "query %s: a principal module and no principal case" (B.name c)
        | l -> l)
  in
  let taken = List.map String.lowercase_ascii (b_tables s) in
  let one case =
    let cx = { qname = B.name c; taken; case; side; batch = false; na = 0; nk = 0; ng = 0; consts = []; ps = B.params c } in
    let b = body cx s in
    ((case, b), List.rev cx.consts)
  in
  let texts = List.map one cases in
  let consts = match texts with (_, k) :: rest -> if List.exists (fun (_, k') -> k' <> k) rest then ice "query %s: the cases' constants differ" (B.name c) else k | [] -> [] in
  let texts = List.map fst texts in
  let row = match s with B.Select _ | B.Count _ -> B.row c | _ -> returned_row (snd (List.hd texts)) in
  let q = { name = B.name c; texts; params = List.map (fun (n, p, ty) -> { pname = n; placeholder = p; pty = ty }) (B.params c); consts; row; side } in
  match scoped_ok q with Ok () -> q | Error m -> ice "query %s: the scoped tree breaks its invariant: %s" q.name m

let tables b =
  let acc = ref [] in
  let add (t : table) = acc := table_names t @ !acc in
  let rec occ o = add o.t; pred o.scope
  and src s = occ s.first; List.iter (fun j -> occ j.occ; pred j.auth) s.joins
  and pred = function
    | True -> ()
    | Cmp (_, x, y) -> value x; value y
    | Is_null v | Not_null v -> value v
    | In (v, l) -> List.iter value (v :: l)
    | And l | Or l -> List.iter pred l
    | Not p -> pred p
    | Exists (s, w) -> src s; pred w
  and value = function Key_of (o, _, w) -> occ o; pred w | _ -> () in
  let assigns l = List.iter (fun a -> value a.v; Option.iter (fun (_, p) -> add p) a.refs) l in
  let stmt = function
    | Select { src = s; where; auth; _ } | Count { src = s; where; auth } -> src s; pred where; pred auth
    | Update { target; set; where; ref_checks; auth } -> occ target; assigns set; pred where; pred ref_checks; pred auth
    | Delete { target; where; auth } -> occ target; pred where; pred auth
    | Insert { into; values; _ } -> add into; assigns values
    | Insert_select { into; values; src = s; where; ref_checks } -> add into; assigns values; src s; pred where; pred ref_checks
  in
  (match b with
   | Single s -> stmt s
   | Batch { resolve; guard; checks; steps; _ } ->
       (match resolve with R_login { row; cond; _ } -> occ row; pred cond | R_staff { cond } -> pred cond | R_none -> ());
       pred guard; pred checks; List.iter (fun (_, s) -> stmt s) steps);
  List.sort_uniq compare !acc

let tables_of_body = tables

module Mutate_for_tests = struct
  type kind =
    | Occ_scope
    | Join_auth
    | Stmt_auth
    | Guard_principal
    | Owner_fill
    | Ref_checks
    | Resolve
    (* content, not shape *)
    | Drop_credentials
    | Drop_require
    | Swap_principal
    | Empty_login_where
    | Alter_witness
    (* a role is trusted only on the table and with the where it implies *)
    | Relabel_unscoped of role
    | Relabel_table

  let drop kind (q : query) =
    (* the where of a principal row's exists (and of Key_of, R_login, R_staff): one kind edits its conjuncts *)
    let row_where (first : occ) w =
      let cs = conjuncts w in
      let role = gen_role first.a in
      let cred = function Cmp (_, _, Principal (Login_field _)) | Cmp (_, Principal (Login_field _), _) -> true | _ -> false in
      let req = function Cmp (Eq, Col x, Int _) | Cmp (Eq, Int _, Col x) -> x.owner = first.a | _ -> false in
      let keep f = conj (List.filter (fun p -> not (f p)) cs) in
      match kind, role with
      | Drop_credentials, Some (Login_row | Staff_row | Principal_row) -> keep cred
      | Drop_require, Some (Login_row | Staff_row | Target_row | Principal_row) -> keep req
      | Empty_login_where, Some (Login_row | Principal_row) -> keep (fun p -> cred p || req p)
      | Alter_witness, Some Staff_row -> keep (function Cmp (_, _, Principal (Staff_field _)) | Cmp (_, Principal (Staff_field _), _) -> true | _ -> false)
      | Alter_witness, Some Target_row -> keep (function Cmp (_, _, Principal (Target_key _)) | Cmp (_, Principal (Target_key _), _) -> true | _ -> false)
      | _ -> w
    in
    (* the principal reference of an owner tie or fill, swapped for another parameter of the principal side *)
    let key_ty = Option.value q.side.key ~default:int_ty in
    let swap = function
      | Principal (Target_key ty) -> (
          match q.side.login with Some { lmatch = (_, p, t) :: _; _ } -> Principal (Login_field (p, t)) | _ -> Principal (Target_key { ty with nullable = true }))
      | Key_of (_, k, _) -> Principal (Target_key k.ty)
      | Principal Resolved -> Principal (Target_key key_ty)
      | Principal (Minted_key (_, ty)) -> Principal (Target_key ty)
      | v -> v
    in
    let swap_scope (o : occ) scope =
      match o.t.cls with
      | Tenant oc when kind = Swap_principal ->
          conj
            (List.map
               (fun p ->
                 match p with
                 | Cmp (Eq, x, y) when col_is o.a oc x && is_principal y -> Cmp (Eq, x, swap y)
                 | Cmp (Eq, y, x) when col_is o.a oc x && is_principal y -> Cmp (Eq, swap y, x)
                 | Exists ({ first; _ }, _) when gen_role first.a = Some Login_row -> Cmp (Eq, Col { owner = o.a; cname = oc; ty = key_ty }, Principal (Target_key key_ty))
                 | p -> p)
               (conjuncts scope))
      | _ -> scope
    in
    (* the table a moved role lands on: the first table of the query that is not the login table *)
    let other =
      let login = match q.side.login with Some l -> lc l.ltable | None -> "" in
      let rec first_other = function
        | [] -> { tname = "zz_other"; cls = Global }
        | (_, b) :: rest -> (
            let ts = List.concat_map (fun n -> if lc n = login then [] else [ n ]) (tables_of_body b) in
            match ts with n :: _ -> { tname = n; cls = Global } | [] -> first_other rest)
      in
      first_other q.texts
    in
    let relabel (o : occ) =
      match kind with
      | Relabel_unscoped r when not (principal_row o.a) -> { o with a = Gen (r, 900); scope = True }
      | Relabel_table when principal_row o.a -> { o with t = other }
      | _ -> o
    in
    let rec occ o = relabel { o with scope = (if kind = Occ_scope && not (principal_row o.a) && scoped_table o.t then True else swap_scope o (pred o.scope)) }
    and src s = { first = occ s.first; joins = List.map (fun j -> { j with occ = occ j.occ; auth = (if kind = Join_auth then True else pred j.auth) }) s.joins }
    and pred = function
      | Cmp (c, x, y) -> Cmp (c, value x, value y)
      | Is_null v -> Is_null (value v)
      | Not_null v -> Not_null (value v)
      | In (v, l) -> In (value v, List.map value l)
      | And l -> And (List.map pred l)
      | Or l -> Or (List.map pred l)
      | Not p -> Not (pred p)
      | Exists (s, w) -> let s = src s in Exists (s, row_where s.first (pred w))
      | True -> True
    and value = function Key_of (o, c, w) -> let o = occ o in Key_of (o, c, row_where o (pred w)) | v -> v in
    let refs p = if kind = Ref_checks then True else pred p in
    let au p = if kind = Stmt_auth then True else pred p in
    let fills l =
      if kind = Owner_fill then List.filter (fun a -> not (is_principal a.v)) l
      else if kind = Swap_principal then List.map (fun a -> if is_principal a.v then { a with v = swap a.v } else a) l
      else l
    in
    let stmt = function
      | Select r -> Select { r with src = src r.src; where = pred r.where; auth = au r.auth }
      | Count r -> Count { src = src r.src; where = pred r.where; auth = au r.auth }
      | Update r -> Update { r with target = occ r.target; where = pred r.where; ref_checks = refs r.ref_checks; auth = au r.auth }
      | Delete r -> Delete { target = occ r.target; where = pred r.where; auth = au r.auth }
      | Insert r -> Insert { r with values = fills r.values }
      | Insert_select r -> Insert_select { r with values = fills r.values; src = src r.src; where = pred r.where; ref_checks = refs r.ref_checks }
    in
    let body = function
      | Single s -> Single (stmt s)
      | Batch r ->
          Batch
            { r with
              resolve =
                (match kind, r.resolve with
                 | Resolve, _ -> R_none
                 | _, R_login l -> R_login { l with cond = row_where l.row (pred l.cond) }
                 | _, R_staff { cond } -> R_staff { cond = pred cond }
                 | _, R_none -> R_none);
              guard = (if kind = Guard_principal then conj (List.filter (function Not_null (Principal _) -> false | _ -> true) (conjuncts r.guard)) else pred r.guard);
              checks = refs r.checks;
              steps = List.map (fun (n, s) -> (n, stmt s)) r.steps }
    in
    { q with texts = List.map (fun (c, b) -> (c, body b)) q.texts }
end
