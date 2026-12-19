(* Structural termination (04 §2 rule 1).

   For each member f of an fn group, walk its body with an environment that maps every local
   binder to its size relation to one of f's parameters: [Some (i, Eq)] (the value is parameter
   i), [Some (i, Lt)] (a strict sub-term of parameter i) or [None] (unknown). Every binder is
   recorded, related or not, so a rebinding shadows both a relation and a group member's name.
   Each call to a group member becomes one size-change graph (caller param -> callee param,
   strict for [Lt]); [Sct] decides the group. Anything no rule covers is unknown and never
   contributes an arc. Exempt members ((partial ..), (decreases ..)) leave the graph entirely.
   Three prelude tables extend the relation: iterators give their fn
   argument's element parameters [Lt] to the collection, converters and destructors keep the
   argument's relation. A [letrec]'s parameters carry an outer relation for calls into the
   enclosing group. The pass is pure: it reads [Tast] and reports. *)

type rel = Lt | Eq

type env = (string * (int * rel) option) list
(* var -> (param index * rel), innermost binder first; [None] = bound, unknown *)

type shape = SVar of string | SField of shape * string | STuple of shape list | SNone
(* a mutable field is [SNone]: set-field! can tie a cycle, so its contents are no sub-term *)

type call = { site : Loc.span * int list; callee : int; args : (Tast.expr * (int * rel) option) list }

(* ---------- tables ---------- *)

(* (module path, nl name, fn argument position, [(element offset from the END of the fn
   argument's parameter list, collection argument position)]). The fn argument is applied to
   elements of the collections, so its element parameters are strict sub-terms of them. The
   number of parameters the iterator supplies is read from the prelude type, never assumed. *)
let iterators : (string list * string * int * (int * int) list) list =
  let list1 n = ([ "List" ], n, 0, [ (0, 1) ]) in
  List.map list1 [ "map"; "iter"; "filter"; "filter_map"; "concat_map"; "exists"; "for_all"; "find?"; "partition"; "mapi"; "iteri" ]
  @ [ ([ "List" ], "fold_left", 0, [ (0, 2) ]);
      ([ "List" ], "fold_right", 0, [ (1, 1) ]);
      ([ "Option" ], "map", 0, [ (0, 1) ]);
      ([ "Option" ], "bind", 1, [ (0, 0) ]);
      ([ "Option" ], "iter", 0, [ (0, 1) ]);
      ([ "Result" ], "map", 0, [ (0, 1) ]);
      ([ "Result" ], "bind", 1, [ (0, 0) ]);
      ([ "Array" ], "map", 0, [ (0, 1) ]);
      ([ "Array" ], "iter", 0, [ (0, 1) ]);
      ([ "Array" ], "fold_left", 0, [ (0, 2) ]);
      ([ "Seq" ], "map", 0, [ (0, 1) ]);
      ([ "Format" ], "pp-list", 0, [ (0, 2) ]);
      ([ "Format" ], "pp-array", 0, [ (0, 2) ]);
      ([ "Format" ], "pp-option", 0, [ (0, 2) ]);
      ([ "Format" ], "pp-result", 0, [ (0, 3) ]);
      ([ "Format" ], "pp-result", 1, [ (0, 3) ]);
      ([ "List" ], "equal", 0, [ (1, 1); (0, 2) ]);
      ([ "List" ], "compare", 0, [ (1, 1); (0, 2) ]);
      ([ "Option" ], "equal", 0, [ (1, 1); (0, 2) ]);
      ([ "Option" ], "compare", 0, [ (1, 1); (0, 2) ]);
      ([ "Result" ], "equal", 0, [ (1, 2); (0, 3) ]);
      ([ "Result" ], "equal", 1, [ (1, 2); (0, 3) ]);
      ([ "Result" ], "compare", 0, [ (1, 2); (0, 3) ]);
      ([ "Result" ], "compare", 1, [ (1, 2); (0, 3) ]) ]

(* Size-preserving conversions: argument 0 is the collection, the result has its relation. *)
let converters : (string list * string) list = [ ([ "Array" ], "to_list"); ([ "Array" ], "of_list"); ([ "List" ], "rev") ]

(* Views: the result's sub-terms are sub-terms of the argument at the position. *)
let destructors : (string list * string * int) list =
  [ ([ "Yojson"; "Safe" ], "view", 0); ([ "Yojson"; "Safe" ], "member?", 1); ([ "Sexp" ], "field?", 1);
    ([ "Req" ], "view-json", 0); ([ "Req" ], "member?", 1) ]

let prelude_item path name : Env.value_info option =
  let rec descend (m : Env.modenv) = function
    | [] -> Some m
    | s :: rest -> Option.bind (Hashtbl.find_opt m.modules s) (fun m -> descend m rest)
  in
  Option.bind (descend (Env.prelude ()) path) (fun m -> Hashtbl.find_opt m.values name)

let table_names () =
  List.sort_uniq compare
    (List.map (fun (p, n, _, _) -> (p, n)) iterators @ converters @ List.map (fun (p, n, _) -> (p, n)) destructors)

let rec arrow_params t = match Ty.repr t with Ty.TArrow (_, a, r) -> a :: arrow_params r | _ -> []

(* The tables resolved through the prelude once: (module path, OCaml name) -> entries. [Tast.Var]
   carries the module path and the item's OCaml name, so a use is matched on that pair. *)
type entry = Iter of int * int * (int * int) list | Conv | Dest of int

let resolved : (string list * string, entry list) Hashtbl.t Lazy.t =
  lazy
    (let t = Hashtbl.create 64 in
     let add path name entry =
       match prelude_item path name with
       | Some vi ->
           let k = (path, vi.Env.ml_name) in
           Hashtbl.replace t k (Option.value ~default:[] (Hashtbl.find_opt t k) @ [ entry ])
       | None -> ()
     in
     List.iter
       (fun (path, name, fp, elems) ->
         Option.iter
           (fun (vi : Env.value_info) ->
             match List.nth_opt (arrow_params vi.scheme.body) fp with
             | Some fty -> add path name (Iter (fp, List.length (arrow_params fty), elems))
             | None -> ())
           (prelude_item path name))
       iterators;
     List.iter (fun (path, name) -> add path name Conv) converters;
     List.iter (fun (path, name, k) -> add path name (Dest k)) destructors;
     t)

let entries (h : Tast.expr) =
  match h.e with
  | Var { ml; path; _ } when path <> [] -> Option.value ~default:[] (Hashtbl.find_opt (Lazy.force resolved) (path, ml))
  | _ -> []

(* The iterator entries for an application head: (fn position, parameters the iterator supplies
   to the fn argument, element offsets -> collection positions). *)
let iterator_uses h = List.filter_map (function Iter (fp, n, elems) -> Some (fp, n, elems) | _ -> None) (entries h)

(* The argument whose shape an application has: a converter's collection or a destructor's view. *)
let view_arg h = List.find_map (function Conv -> Some 0 | Dest k -> Some k | Iter _ -> None) (entries h)

let offset_name = function 0 -> "last" | 1 -> "second-to-last" | k -> Printf.sprintf "%d from last" k

let tables_doc () =
  let q p n = "`" ^ String.concat "." (p @ [ n ]) ^ "`" in
  let elems es = String.concat ", " (List.map (fun (o, c) -> Printf.sprintf "%s ← %d" (offset_name o) c) es) in
  String.concat "\n"
    ([ "Iterators (argument positions are 0-based; the element parameter is counted from the end of the fn argument's parameters):";
       "";
       "| Function | Fn argument | Element parameter ← collection argument |";
       "|---|---|---|" ]
    @ List.map (fun (p, n, fp, es) -> Printf.sprintf "| %s | %d | %s |" (q p n) fp (elems es)) iterators
    @ [ ""; "Size-preserving converters (argument 0 is the collection; the result has its relation):"; ""; "| Function |"; "|---|" ]
    @ List.map (fun (p, n) -> Printf.sprintf "| %s |" (q p n)) converters
    @ [ ""; "Destructors (a match on the result is a match on the argument):"; ""; "| Function | Viewed argument |"; "|---|---|" ]
    @ List.map (fun (p, n, k) -> Printf.sprintf "| %s | %d |" (q p n) k) destructors)
  ^ "\n"

(* ---------- relations ---------- *)

let rec shape_of (e : Tast.expr) =
  match e.e with
  | Var { ml; path = []; _ } -> SVar ml
  | Field (x, f, false, _) -> SField (shape_of x, f)
  | Tuple es -> STuple (List.map shape_of es)
  | App (h, args) -> (
      match Option.bind (view_arg h) (List.nth_opt args) with Some x -> shape_of x | None -> SNone)
  | _ -> SNone

let smaller = Option.map (fun (i, _) -> (i, Lt))

let rec rel_of (env : env) = function
  | SVar x -> Option.join (List.assoc_opt x env)
  | SField (s, _) -> smaller (rel_of env s)
  | STuple _ | SNone -> None

let unknown names (env : env) : env = List.map (fun x -> (x, None)) names @ env

(* The variables of [p] for a matched value at relation [r]: top-level variables keep [r],
   everything strictly inside a constructor, cons, list, tuple or record pattern is [Lt]. *)
let rec binds r (p : Tast.pat) =
  match p with
  | PWild | PLit _ -> []
  | PVar x -> [ (x, r) ]
  | PAs (q, x) -> (x, r) :: binds r q
  | POr alts -> agree (List.map (binds r) alts)
  | PCtor (_, ps, _, _, _) | PList ps | PTuple ps -> List.concat_map (binds (smaller r)) ps
  | PCons (a, b) -> binds (smaller r) a @ binds (smaller r) b
  | PRecord (fs, _) -> List.map (fun (_, x, mut) -> (x, if mut then None else smaller r)) fs

(* Or-pattern alternatives bind the same names; a name keeps a relation only when all agree. *)
and agree = function
  | [] -> []
  | b0 :: rest ->
      List.map (fun (x, r) -> (x, if List.for_all (fun b -> List.assoc_opt x b = Some r) rest then r else None)) b0

(* a tuple shape is matched component-wise. *)
let rec shape_binds env shape (p : Tast.pat) =
  match (shape, p) with
  | STuple ss, PTuple ps when List.length ss = List.length ps -> List.concat (List.map2 (shape_binds env) ss ps)
  | STuple _, PAs (q, x) -> (x, None) :: shape_binds env shape q
  | STuple _, POr alts -> agree (List.map (shape_binds env shape) alts)
  | _ -> binds (rel_of env shape) p

let bind_pat env shape p : env = shape_binds env shape p @ env

(* ---------- recursive calls ---------- *)

(* [group]: nl name -> (member index, arity, parameter labels) *)
let member group (env : env) (e : Tast.expr) =
  match e.e with
  | Var { ml; path = []; _ } when not (List.mem_assoc ml env) -> List.assoc_opt ml group
  | _ -> None

let arg_rel env a = rel_of env (shape_of a)

(* ((lambda (p..) body) a..) binds each p at its argument's relation. *)
let beta env ps args : env =
  List.mapi (fun k (p, _) -> (p, Option.bind (List.nth_opt args k) (arg_rel env))) ps @ env

(* outer relation of a letrec parameter: the join over every call site (Bot = no site yet). *)
type outer = Bot | Rel of int * rel | Unknown

let join a b =
  match (a, b) with
  | Bot, x | x, Bot -> x
  | Rel (i, r), Rel (j, s) when i = j -> Rel (i, if r = Lt && s = Lt then Lt else Eq)
  | _ -> Unknown

(* Memo for [letrec_outer], keyed by the [Letrec] node (physically) and the enclosing environment:
   the walks of an outer letrec reach a nested one many times in the same environment. *)
let outer_cache : ((string * (string * Ty.t) list * Ty.lbl list * Tast.expr) list * (string * (int * rel) option option) list * (int * rel) option list list) list ref = ref []

(* The unqualified variables a [Letrec] node mentions, memoised by node. *)
let vars_cache : ((string * (string * Ty.t) list * Ty.lbl list * Tast.expr) list * string list) list ref = ref []

let node_vars fns body =
  match List.find_opt (fun (f, _) -> f == fns) !vars_cache with
  | Some (_, v) -> v
  | None ->
      let acc = ref [] in
      let see (e : Tast.expr) = match e.e with Var { ml; path = []; _ } -> acc := ml :: !acc | _ -> () in
      List.iter (fun (_, _, _, b) -> Infer.iter_expr see b) fns;
      Infer.iter_expr see body;
      let v = List.sort_uniq compare !acc in
      vars_cache := (fns, v) :: !vars_cache;
      v

let rec walk group env acc (e : Tast.expr) =
  let go = walk group env acc in
  let record (site : Tast.expr) callee args = acc := { site = (site.loc, site.path); callee; args } :: !acc in
  (* a member's defaulted optional given [Some e] passes [e] to the body; any
     other argument of one is unrelated (an omitted one is the default, an atom of the callee's
     scope). The labels travel with the group entry: a letrec's own group has none. *)
  let member_rels ls args =
    List.mapi
      (fun k (a : Tast.expr) ->
        match (List.nth_opt ls k, a.e) with
        | Some (Tast.POptional (_, Some _) as l), Ctor _ -> (
            match Tast.param_value l a with Some v -> (v, arg_rel env v) | None -> (a, None))
        | Some (Tast.POptional (_, Some _)), _ -> (a, None)
        | _ -> (a, arg_rel env a))
      args
  in
  match e.e with
  | Lit _ | Todo _ | Unreachable | Omit -> ()
  | Var _ -> Option.iter (fun (c, _, _) -> record e c []) (member group env e)
  | App (h, args) -> (
      match (member group env h, h.e) with
      | Some (c, _, ls), _ -> List.iter go args; record e c (member_rels ls args)
      | None, Lambda (ps, body) -> List.iter go args; walk group (beta env ps args) acc body
      | None, _ ->
          let uses = iterator_uses h in
          List.iteri (fun k a -> if not (List.exists (fun (fp, _, _) -> fp = k) uses) then go a) args;
          List.iter (fun (fp, n, elems) -> Option.iter (fun f -> iter_fn group env acc args f n elems) (List.nth_opt args fp)) uses;
          go h)
  | Ctor { args = es; _ } | List es | Tuple es | Do es -> List.iter go es
  | Record (fs, _) -> List.iter (fun (_, x) -> go x) fs
  | Update (r, fs, _) -> go r; List.iter (fun (_, x) -> go x) fs
  | Field (x, _, _, _) | Coerce (x, _) | Deref x | Ref x -> go x
  | If (a, b, c) -> go a; go b; go c
  | Set (a, b) | Div (a, b) | Rem (a, b) | SetField (a, _, b, _) | RuntimeCheck (_, a, b) -> go a; go b
  | Assert (x, _) | Assume x -> go x
  | Lambda (ps, body) -> walk group (unknown (List.map fst ps) env) acc body
  | Let (bs, body) -> walk group (List.fold_left (let_bind group acc) env bs) acc body
  | Parallel { pool; binds; body } ->
      (* 07 §6: every branch is walked in the OUTER environment (a branch cannot see another's
         name); the names, related to the outer binders, are bound for the body only *)
      go pool;
      List.iter (fun (_, x) -> go x) binds;
      walk group (List.map (fun (n, x) -> (n, arg_rel env x)) binds @ env) acc body
  | Unsafe (x, _) -> go x
  | LetQ { binds; body; _ } ->
      walk group (List.fold_left (fun env (p, x, _) -> let_bind group acc env (p, x)) env binds) acc body
  | Letrec (fns, body) ->
      let outer = letrec_outer env fns body in
      let env = unknown (List.map (fun (n, _, _, _) -> n) fns) env in
      List.iter2 (fun (_, ps, _, b) rels -> walk group (List.map2 (fun (p, _) r -> (p, r)) ps rels @ env) acc b) fns outer;
      walk group env acc body
  | Match (s, clauses) ->
      go s;
      let shape = shape_of s in
      List.iter
        (fun (c : Tast.clause) ->
          let env = bind_pat env shape c.pat in
          Option.iter (walk group env acc) c.guard;
          walk group env acc c.body)
        clauses

(* the fn argument [f] of an iterator that supplies it [n] arguments, with [elems] mapping
   an offset from the end of those arguments to the collection it is an element of. *)
and iter_fn group env acc args (f : Tast.expr) n elems =
  let go = walk group env acc in
  let rels = List.map (fun (off, cpos) -> (off, Option.bind (List.nth_opt args cpos) (fun c -> smaller (arg_rel env c)))) elems in
  let at off = Option.join (List.assoc_opt off rels) in
  let coll off = Option.bind (List.assoc_opt off elems) (List.nth_opt args) in
  match f.e with
  | Lambda (ps, body) when List.length ps = n ->
      walk group (List.mapi (fun i (p, _) -> (p, at (n - 1 - i))) ps @ env) acc body
  | _ -> (
      let head, sup = match f.e with App (g, sup) -> (g, sup) | _ -> (f, []) in
      match member group env head with
      | Some (c, arity, _) when arity - List.length sup = n ->
          List.iter go sup;
          let missing =
            List.init n (fun i ->
                let off = n - 1 - i in
                match (at off, coll off) with Some r, Some x -> (x, Some r) | _ -> (f, None))
          in
          acc := { site = (f.loc, f.path); callee = c; args = List.map (fun a -> (a, arg_rel env a)) sup @ missing } :: !acc
      | _ -> go f)

(* Sequential let: the initialiser sees the earlier binders; a pattern is matched against the
   initialiser's shape like a one-clause match. *)
and let_bind group acc env (p, x) : env =
  walk group env acc x;
  match p with PVar v -> (v, arg_rel env x) :: env | p -> bind_pat env (shape_of x) p

(* A letrec parameter's outer relation, sound for internal calls that grow an argument: the join
   over the external sites (in [body], at the enclosing relations) and over the internal calls
   (an argument related to the calling local function's parameter j carries j's outer relation,
   strictly if either step is strict; an unrelated argument is unknown), to a fixpoint. *)
and letrec_outer env fns body =
  let vars = node_vars fns body in
  (* only the entries of names the node mentions can change its result *)
  let key = List.map (fun x -> (x, List.assoc_opt x env)) vars in
  match List.find_opt (fun (f, k, _) -> f == fns && k = key) !outer_cache with
  | Some (_, _, r) -> r
  | None ->
      let r = letrec_outer_uncached env fns body in
      outer_cache := (fns, key, r) :: !outer_cache;
      r

and letrec_outer_uncached env fns body =
  let local = List.mapi (fun i (n, ps, _, _) -> (n, (i, List.length ps, []))) fns in
  let env_ext = List.filter (fun (x, _) -> not (List.mem_assoc x local)) env in
  let ext = ref [] in
  walk local env_ext ext body;
  let internal =
    List.concat
      (List.mapi
         (fun i (_, ps, _, b) ->
           let acc = ref [] in
           walk local (List.mapi (fun k (x, _) -> (x, Some (k, Eq))) ps) acc b;
           List.map (fun c -> (i, c)) !acc)
         fns)
  in
  let st = Array.of_list (List.map (fun (_, ps, _, _) -> Array.make (List.length ps) Bot) fns) in
  let changed = ref true in
  let add c k v =
    let v' = join st.(c).(k) v in
    if v' <> st.(c).(k) then (st.(c).(k) <- v'; changed := true)
  in
  let site src (c : call) = Array.iteri (fun k _ -> add c.callee k (match List.nth_opt c.args k with Some (_, r) -> src r | None -> Unknown)) st.(c.callee) in
  List.iter (site (function Some (i, r) -> Rel (i, r) | None -> Unknown)) !ext;
  while !changed do
    changed := false;
    List.iter
      (fun (f, c) ->
        site
          (function
            | Some (j, r) -> (
                match st.(f).(j) with Rel (i, s) -> Rel (i, if r = Lt || s = Lt then Lt else Eq) | o -> o)
            | None -> Unknown)
          c)
      internal
  done;
  Array.to_list (Array.map (fun a -> Array.to_list (Array.map (function Rel (i, r) -> Some (i, r) | Bot | Unknown -> None) a)) st)

let calls ?(labels = []) ~group ~params body =
  let acc = ref [] in
  let group = List.map (fun (n, (i, k)) -> (n, (i, k, Option.value (List.assoc_opt i labels) ~default:[]))) group in
  walk group (List.mapi (fun i x -> (x, Some (i, Eq))) params) acc body;
  List.rev !acc

(* ---------- messages ---------- *)

(* Drop a hygiene mark: name__12 -> name. *)
let strip_mark s =
  let n = String.length s in
  let rec digits k = if k > 0 && s.[k - 1] >= '0' && s.[k - 1] <= '9' then digits (k - 1) else k in
  let k = digits n in
  if k < n && k > 2 && s.[k - 1] = '_' && s.[k - 2] = '_' then String.sub s 0 (k - 2) else s

let rec source (e : Tast.expr) =
  match e.e with
  | Var { ml; path; _ } -> String.concat "." (path @ [ strip_mark ml ])
  | Field (x, f, _, _) -> Printf.sprintf "(. %s %s)" (source x) f
  | _ -> "…"

(* A group member: a top-level [fn] or a [letrec] function. *)
type member_fn = { name : string; ml : string; params : string list; labels : Tast.plabel list; body : Tast.expr; exempt : bool }

let param (f : member_fn) i = strip_mark (List.nth f.params i)
let arity (f : member_fn) = List.length f.params

let clause caller callee j (a, r) =
  let arg = Printf.sprintf "argument %d `%s`" (j + 1) (source a) in
  match r with
  | Some (i, Eq) -> Printf.sprintf "%s is parameter `%s` (not smaller than `%s`)" arg (param caller i) (param callee j)
  | Some (i, Lt) -> Printf.sprintf "%s is smaller than parameter `%s`" arg (param caller i)
  | None -> arg ^ " is not a sub-term of a parameter"

let clauses caller (callee : member_fn) c =
  let n = arity callee and k = List.length c.args in
  let given = List.mapi (clause caller callee) (List.filteri (fun j _ -> j < n) c.args) in
  if k >= n then given
  else if k = 0 then given @ [ Printf.sprintf "`%s` is used as a value, so its arguments are unknown" callee.name ]
  else given @ [ Printf.sprintf "`%s` is applied to %d of its %d arguments" callee.name k n ]

(* The cycle through the culprit's calls, from the first call's caller back to it. *)
let cycle (sites : (int * call) array) ids =
  let f0, c0 = sites.(List.hd ids) in
  let rec follow cur steps =
    if cur = f0 || steps = 0 then [ cur ]
    else
      match List.find_opt (fun id -> fst sites.(id) = cur) ids with
      | Some id -> cur :: follow (snd sites.(id)).callee (steps - 1)
      | None -> [ cur ]
  in
  f0 :: follow c0.callee (List.length ids)

let message (fns : member_fn array) sites ids =
  let caller, c = sites.(List.hd ids) in
  let body = String.concat "; " (clauses fns.(caller) fns.(c.callee) c) in
  match cycle sites ids with
  | [ a; b ] when a = b -> Printf.sprintf "recursive call to `%s` does not decrease: %s" fns.(c.callee).name body
  | path ->
      let names = String.concat " → " (List.map (fun i -> fns.(i).name) path) in
      Printf.sprintf "recursive cycle `%s` does not decrease; %s" names body

(* ---------- the group check ---------- *)

let hint title = { Diag.title; applicability = Hint; kind = None; cls = Local; edits = [] }

let exempt_attrs attrs = List.exists (function Ast.Partial _ | Ast.Decreases _ -> true | _ -> false) attrs

let graph (fns : member_fn array) id (caller, c) =
  let n = arity fns.(c.callee) in
  let arc j (_, r) =
    match r with Some (i, r) when j < n -> [ { Sct.src = i; dst = j; strict = r = Lt } ] | _ -> []
  in
  let arcs = if List.length c.args < n then [] else List.concat (List.mapi arc c.args) in
  { Sct.from_fn = caller; to_fn = c.callee; arcs; sites = [ id ] }

(* Secondaries: each clause of the first call on its argument, then each other call of the
   culprit labelled with its own clauses. *)
let secondaries (fns : member_fn array) sites ids =
  let caller, c = sites.(List.hd ids) in
  let n = arity fns.(c.callee) in
  let on_arg j ((a : Tast.expr), r) = if j < n then [ (a.loc, a.path, clause fns.(caller) fns.(c.callee) j (a, r)) ] else [] in
  let other id =
    let caller, c = sites.(id) in
    (fst c.site, snd c.site, String.concat "; " (clauses fns.(caller) fns.(c.callee) c))
  in
  List.concat (List.mapi on_arg c.args) @ List.map other (List.tl ids)

let report_at ~report sites id ?secondary ~fixes msg =
  let span, path = (snd sites.(id)).site in
  report (Diag.make ~code:"total/no-decrease" ~span ~path ?secondary ~fixes msg)

let lift_hint = "lift it to a top-level fn to use (decreases e) or (partial \"reason\")"

let check_members ~report ~local (fns : member_fn list) =
  let fns = Array.of_list (List.filter (fun f -> not f.exempt) fns) in
  let group = Array.to_list (Array.mapi (fun i (f : member_fn) -> (f.ml, (i, arity f))) fns) in
  let labels = Array.to_list (Array.mapi (fun i (f : member_fn) -> (i, f.labels)) fns) in
  let per_fn i (f : member_fn) = List.map (fun c -> (i, c)) (calls ~labels ~group ~params:f.params f.body) in
  (* recursion is what the walk finds, never [fn.recursive]: no call to a member, nothing to prove *)
  let sites = Array.of_list (List.concat (List.mapi per_fn (Array.to_list fns))) in
  let graphs = List.mapi (graph fns) (Array.to_list sites) in
  match Sct.terminates ~max_graphs:10_000 graphs with
  | Ok () -> ()
  | Error (`Culprit g) ->
      let ids = List.sort_uniq compare g.sites in
      report_at ~report sites (List.hd ids) (message fns sites ids) ~secondary:(secondaries fns sites ids)
        ~fixes:
          (if local then [ hint lift_hint ]
           else
             [ hint "add (decreases e) with an int measure that shrinks on every recursive call";
               hint "mark it (partial \"reason\") if it is an event loop" ])
  | Error `Too_complex ->
      report_at ~report sites 0 "recursion pattern too complex for the structural check" ~fixes:[ hint (if local then lift_hint else "add (decreases e)") ]

(* A fn's body with its contracts around it, as it runs under --runtime-checks: calls in
   (requires ..)/(ensures ..) are calls of the fn. *)
let of_fn (f : Tast.fn) =
  { name = f.name; ml = f.ml; params = List.map fst f.params; labels = f.labels; body = Instrument.contracts f; exempt = exempt_attrs f.attrs }

(* 04 §2 rule 2: a (decreases) member leaves the size-change graph, so a cycle
   through it would vanish from both checkers. In a group where any member declares (decreases),
   every member declares one or is (partial); the calls between measured members are then refinement
   obligations on one shared order (06 §6). *)
let check_measured ~report (fns : Tast.fn list) =
  let has_dec (f : Tast.fn) = List.exists (function Ast.Decreases _ -> true | _ -> false) f.attrs in
  if List.length fns > 1 && List.exists has_dec fns then
    List.iter
      (fun (f : Tast.fn) ->
        if not (exempt_attrs f.attrs) then
          let path = match List.rev f.body.path with _ :: r -> List.rev r | [] -> [] in
          let mates = String.concat ", " (List.filter_map (fun (g : Tast.fn) -> if has_dec g then Some ("`" ^ g.name ^ "`") else None) fns) in
          report
            (Diag.make ~code:"total/no-decrease" ~span:f.body.loc ~path
               ~fixes:[ hint "add (decreases e) with an int measure that shrinks on every call into the group"; hint "mark it (partial \"reason\")" ]
               (Printf.sprintf "every member of a group with (decreases) must declare a measure: `%s` has none, and is mutually recursive with %s" f.name mates)))
      fns

let check_group ~report (fns : Tast.fn list) =
  check_measured ~report fns;
  check_members ~report ~local:false (List.map of_fn fns)

(* Each [letrec] is its own group over its functions' parameters; it has no attributes, so it is
   never exempt (04 §2). *)
let check_letrecs ~report (body : Tast.expr) =
  Infer.iter_expr
    (fun (e : Tast.expr) ->
      match e.e with
      | Letrec (fns, _) ->
          check_members ~report ~local:true
            (List.map
               (* a letrec function has no defaults: its arguments are its body values *)
               (fun (n, ps, _, b) -> { name = strip_mark n; ml = n; params = List.map fst ps; labels = []; body = b; exempt = false })
               fns)
      | _ -> ())
    body

(* ---------- total/partial-in-logic ---------- *)

(* Direct references only: a [requires]/[ensures]/[decreases] predicate that names a (partial)
   fn. Every fn of the file is recorded with its module path (outermost first) and whether it is
   partial. The predicate is parsed as an expression, so its own binders (let, lambda, match,
   letrec) shadow. An unqualified [f] resolves to the innermost module, starting at the use's own
   and going outwards, that declares a fn [f]; a qualified [Q.f] to a module whose path ends with
   [Q]. It is reported only when that declaration is partial. The fn's parameters and [result]
   shadow unqualified names. A partial fn named in its own predicate is rejected too: logic must
   be total. *)
let rec all_fns mp tops =
  List.concat_map
    (function
      | Tast.TMeasure f -> [ (mp, f.name, false) ]
      | Tast.TFn fns ->
          List.map
            (fun (f : Tast.fn) -> (mp, f.name, List.exists (function Ast.Partial _ -> true | _ -> false) f.attrs))
            fns
      | TModule { name; body; _ } | TFunctor { name; body; _ } -> all_fns (mp @ [ name ]) body
      | _ -> [])
    tops

let rec is_prefix p l = match (p, l) with [], _ -> true | x :: p, y :: l -> x = y && is_prefix p l | _ -> false
let is_suffix q l = is_prefix (List.rev q) (List.rev l)

let rec drop_last = function [] | [ _ ] -> [] | x :: r -> x :: drop_last r

let check_logic ~report decls mp (f : Tast.fn) =
  let bound = "result" :: List.map (fun (p, _) -> strip_mark p) f.params in
  let partial name = function
    | [] ->
        let rec up m =
          match List.filter (fun (m', n, _) -> n = name && m' = m) decls with
          | [] -> if m = [] then false else up (drop_last m)
          | ds -> List.exists (fun (_, _, p) -> p) ds
        in
        up mp
    | q -> List.exists (fun (m, n, p) -> p && n = name && is_suffix q m) decls
  in
  let check kind (pred : Sexp.t) =
    match Core_parse.expr pred with
    | Error _ -> ()
    | Ok pe ->
        List.iter
          (fun (q, name, (a : Ast.expr)) ->
            if (q <> [] || not (List.mem name bound)) && partial name q then
              report
                (Diag.make ~code:"total/partial-in-logic" ~span:a.loc ~path:a.path
                   (Printf.sprintf "partial function `%s` used in %s" name kind)))
          (Order.refs pe)
  in
  List.iter
    (function
      | Ast.Requires p -> check "requires" p
      | Ensures p -> check "ensures" p
      | Decreases p -> check "decreases" p
      | _ -> ())
    f.attrs

let rec check_tops ~report partials mp tops =
  List.iter
    (function
      | Tast.TMeasure f ->
          (* a measure is a fn group of one: structural by construction, but still checked *)
          check_group ~report [ f ];
          check_letrecs ~report (Instrument.contracts f)
      | Tast.TFn fns ->
          check_group ~report fns;
          List.iter (fun (f : Tast.fn) -> check_letrecs ~report (Instrument.contracts f); check_logic ~report partials mp f) fns
      | TVal { body; _ } | TTest (_, body) | TTestIo (_, body) -> check_letrecs ~report body
      | TProperty { body; binds; _ } -> check_letrecs ~report body; List.iter (fun (_, b) -> check_letrecs ~report b) binds
      | TModule { name; body; _ } | TFunctor { name; body; _ } -> check_tops ~report partials (mp @ [ name ]) body
      | _ -> ())
    tops

(* ---------- lemmas ---------- *)

(* The source text of [sp], whitespace runs as one space (the arguments' text in messages). *)
let source_text src (sp : Loc.span) =
  match src with
  | Some s when sp <> Loc.dummy && 0 <= sp.start.off && sp.start.off < sp.stop.off && sp.stop.off <= String.length s ->
      let t = String.sub s sp.start.off (sp.stop.off - sp.start.off) in
      let b = Buffer.create (String.length t) in
      let space = ref false in
      String.iter
        (fun c ->
          if c = ' ' || c = '\n' || c = '\t' || c = '\r' then space := true
          else (
            if !space && Buffer.length b > 0 then Buffer.add_char b ' ';
            space := false;
            Buffer.add_char b c))
        t;
      Some (Buffer.contents b)
  | _ -> None

let children (e : Tast.expr) : Tast.expr list =
  match e.e with
  | Lit _ | Var _ | Todo _ | Unreachable | Omit -> []
  | Ctor { args; _ } | List args | Tuple args | Do args -> args
  | App (x, xs) -> x :: xs
  | Record (fs, _) -> List.map snd fs
  | Update (x, fs, _) -> x :: List.map snd fs
  | Field (x, _, _, _) | Deref x | Ref x | Coerce (x, _) | Lambda (_, x) | Unsafe (x, _) -> [ x ]
  | RuntimeCheck (_, p, k) -> [ p; k ]
  | Assert (x, _) | Assume x -> [ x ]
  | Let (bs, b) -> List.map snd bs @ [ b ]
  | LetQ { binds; body; _ } -> List.map (fun (_, x, _) -> x) binds @ [ body ]
  | Letrec (fs, b) -> List.map (fun (_, _, _, x) -> x) fs @ [ b ]
  | If (a, b, c) -> [ a; b; c ]
  | Match (s, cls) -> s :: List.concat_map (fun (c : Tast.clause) -> Option.to_list c.guard @ [ c.body ]) cls
  | Set (a, b) | Div (a, b) | Rem (a, b) | SetField (a, _, b, _) -> [ a; b ]
  | Parallel { pool; binds; body } -> (pool :: List.map snd binds) @ [ body ]

(* a binder, a literal, or a chain of immutable field reads on a binder *)
let rec lemma_atom (e : Tast.expr) =
  match e.e with
  | Lit _ -> true
  | Var { lemma; _ } -> not lemma
  | Field (x, _, false, _) -> field_chain x
  | _ -> false

and field_chain (e : Tast.expr) =
  match e.e with Var { lemma = false; _ } -> true | Field (x, _, false, _fp) -> field_chain x | _ -> false

let is_unit t = match Ty.repr t with Ty.TCon ({ modpath = []; name = "unit" }, []) -> true | _ -> false

(* Statement positions: outside a lemma body a non-last element of a [do]; inside one, every
   unit-typed position (a [do] element, a [match] arm, an [if] branch, a [let] body, the body). A
   lambda or letrec body is never one. *)
let rec check_lemma_calls ?(pred = false) ~report ~src ~inl (root : Tast.expr) =
  let name_of (h : Tast.expr) =
    match source_text src h.loc with
    | Some t -> t
    | None -> ( match h.e with Var { ml; path; _ } -> String.concat "." (path @ [ strip_mark ml ]) | _ -> "?")
  in
  let in_value (h : Tast.expr) (at : Tast.expr) =
    report
      (Diag.make ~code:"refine/lemma-in-value" ~span:at.loc ~path:at.path
         ~fixes:[ hint "call the lemma as a statement: a non-last element of a (do ..)" ]
         (Printf.sprintf "lemma `%s` can only be called as a statement; its result is a proof, not a value" (name_of h)))
  in
  let arg (a : Tast.expr) =
    if not (lemma_atom a) then (
      let t = Option.value (source_text src a.loc) ~default:"the argument" in
      report
        (Diag.make ~code:"refine/lemma-arg" ~span:a.loc ~path:a.path
           ~fixes:[ hint (Printf.sprintf "bind `%s` with `let` and pass the binder" t) ]
           (Printf.sprintf "a lemma argument must be a binder, a literal or an immutable field read; bind `%s` with `let` first" t)))
  in
  let rec go ~inl ~stmt (e : Tast.expr) =
    let stmt = stmt && not pred in
    let sub = stmt && inl in
    match e.e with
    | App (({ e = Var { lemma = true; _ }; _ } as h), args) ->
        if not (stmt && is_unit e.ty) then in_value h e;
        List.iter arg args;
        List.iter (go ~inl ~stmt:false) args
    | Var { lemma = true; _ } -> in_value e e
    | Do xs ->
        let n = List.length xs in
        List.iteri (fun i x -> go ~inl ~stmt:(i < n - 1 || sub) x) xs
    | Match (sc, cls) ->
        go ~inl ~stmt:false sc;
        List.iter (fun (c : Tast.clause) -> Option.iter (go ~inl ~stmt:false) c.guard; go ~inl ~stmt:sub c.body) cls
    | If (c, a, b) -> go ~inl ~stmt:false c; go ~inl ~stmt:sub a; go ~inl ~stmt:sub b
    | Let (bs, b) -> List.iter (fun (_, x) -> go ~inl ~stmt:false x) bs; go ~inl ~stmt:sub b
    | Coerce (x, _) | Unsafe (x, _) -> go ~inl ~stmt x
    | Assert (x, _) | Assume x -> check_lemma_calls ~pred:true ~report ~src ~inl:false x
    | Lambda (_, b) -> go ~inl:false ~stmt:false b
    | Letrec (fs, b) -> List.iter (fun (_, _, _, x) -> go ~inl:false ~stmt:false x) fs; go ~inl ~stmt:sub b
    | _ -> List.iter (go ~inl ~stmt:false) (children e)
  in
  go ~inl ~stmt:inl root

(* the site of a fn: its body's span and the path of its form *)
let fn_site (f : Tast.fn) = (f.body.loc, match List.rev f.body.path with _ :: r -> List.rev r | [] -> [])

(* 04 §4: a capability (Eio, Par) or a mutable type (ref, array, atomic, mutex, a record with a
   mutable field) *)
let rec impure_ty typedefs t =
  match Ty.repr t with
  | Ty.TCon ({ modpath = ("Eio" | "Par") :: _; _ }, _) -> true
  | TCon ({ modpath = []; name = "ref" | "array" | "atomic" | "mutex" | "domain_local" }, _) -> true
  | TCon (p, args) ->
      List.exists
        (fun (d : Tast.typedef) -> d.dpath = p && match d.ddef with `Record fs -> List.exists (fun (_, _, m) -> m) fs | _ -> false)
        typedefs
      || List.exists (impure_ty typedefs) args
  | TTuple ts -> List.exists (impure_ty typedefs) ts
  | _ -> false

(* The user definitions a lemma's code may reach, by path (module path @ name): fns and measures
   (their bodies run when called) and vals (a val bound to a lambda runs its body). *)
type reach_def = RFn of Tast.fn | RVal of Tast.expr

let rec reach_defs mp tops =
  List.concat_map
    (function
      | Tast.TFn fns -> List.map (fun (f : Tast.fn) -> (mp @ [ f.name ], RFn f)) fns
      | TMeasure f -> [ (mp @ [ f.name ], RFn f) ]
      | TVal { name; body; _ } -> [ (mp @ [ name ], RVal body) ]
      | TModule { name; body; _ } | TFunctor { name; body; _ } -> reach_defs (mp @ [ name ]) body
      | _ -> [])
    tops

let rec pat_vars (p : Tast.pat) =
  match p with
  | PWild | PLit _ -> []
  | PVar x -> [ x ]
  | PCtor (_, ps, _, _, _) | PList ps | PTuple ps | POr ps -> List.concat_map pat_vars ps
  | PCons (a, b) -> pat_vars a @ pat_vars b
  | PRecord (fs, _) -> List.map (fun (_, x, _) -> x) fs
  | PAs (p, x) -> x :: pat_vars p

let is_arrow t = match Ty.repr t with Ty.TArrow _ -> true | _ -> false

(* Does a value of this type hold a function anywhere (an arrow under lists, options, tuples,
   rows, or the fields and payloads of the file's own types)? A type variable does not: in a body
   it is a locally abstract constant and cannot be applied. *)
let contains_arrow typedefs (t : Ty.t) =
  let rec go seen (t : Ty.t) =
    match Ty.repr t with
    | TArrow _ -> true
    | TVar _ -> false
    | TTuple ts -> List.exists (go seen) ts
    | TRow { tags; _ } -> List.exists (fun (_, p) -> match p with Some p -> go seen p | None -> false) tags
    | TCon (p, args) ->
        List.exists (go seen) args
        || (not (List.mem p seen))
           && List.exists
                (fun (d : Tast.typedef) ->
                  d.dpath = p
                  &&
                  let seen = p :: seen in
                  match d.ddef with
                  | `Record fs -> List.exists (fun (_, t, _) -> go seen t) fs
                  | `Variant cs -> List.exists (fun (_, ts) -> List.exists (go seen) ts) cs
                  | `Gadt cs -> List.exists (fun (_, _, ts, _) -> List.exists (go seen) ts) cs
                  | `Alias t -> go seen t
                  | `Abstract -> false)
                typedefs
  in
  go [] t

(* What a body does that a lemma may not (06 §5), each body a lemma reaches judged alike: a
   reason for [total/lemma-partial] or [total/lemma-impure], and the user fns it calls. The
   whitelist: a call's head (and any function value the body passes on) resolves statically to a
   top-level or module-level [fn], [measure] or [lemma], or to a prelude/.nli item marked (pure)
   and not (partial). A parameter, a local binder (each resolved in its own scope, so a shadowing
   [let] is local), a field read, a [val], a signature value or a computed expression is not
   callable; nor is a local lambda. No binder (a parameter, a pattern variable, a [let], a lambda
   parameter, a [letrec] member) may have a type that contains an arrow anywhere, nor may any
   reference (a global [val], a signature or functor value) to a value of such a type be used
   other than as a whitelisted static head, so no function reaches the body inside data (a typed
   binder is judged at its binding, a pattern variable at its first use, where the tree carries
   its type). Writes, [parallel] and reads of mutable state are impure. [on_nli] sees every prelude or .nli item the body calls or passes on. *)
let whitelist = "a lemma may call only top-level fns, lemmas and pure prelude items"
let pass_whitelist = "a lemma may pass only top-level fns and pure prelude items as functions"
let bind_whitelist = "a lemma may not bind functions"
let ref_whitelist = "a lemma may not use values that carry functions"

let body_faults ~src ~typedefs ?(on_nli = fun _ _ -> ()) ~params (body : Tast.expr) =
  let partial = ref None and impure = ref None and callees = ref [] in
  let set r v = if !r = None then r := Some v in
  let text (e : Tast.expr) =
    match source_text src e.loc with
    | Some t -> t
    | None -> ( match e.e with Var { ml; path; _ } -> String.concat "." (path @ [ strip_mark ml ]) | _ -> "the callee")
  in
  let not_callable (e : Tast.expr) what = set partial (Printf.sprintf "%s; `%s` is %s" whitelist (text e) what) in
  let nli_item (e : Tast.expr) (vi : Env.value_info) =
    on_nli e vi;
    if List.mem Nli.Partial vi.attrs then set partial (Printf.sprintf "%s; `%s` is partial" whitelist (text e))
    else if not (List.mem Nli.Pure vi.attrs) then set impure (Printf.sprintf "%s; `%s` is not pure" whitelist (text e))
  in
  let binder x (t : Ty.t) =
    if contains_arrow typedefs t then set partial (Printf.sprintf "%s: `%s` has type `%s`" bind_whitelist (strip_mark x) (Ty.to_string t))
  in
  (* a let or match pattern's own binder has the bound value's type; a nested one is judged at its use *)
  let pat_binder (p : Tast.pat) (t : Ty.t) = match p with PVar x | PAs (_, x) -> binder x t | _ -> () in
  (* a function the body calls or passes on *)
  let callable scope (e : Tast.expr) =
    match e.e with
    | Var { lemma = true; _ } -> ()
    | Var { ml; _ } when List.mem_assoc ml scope -> not_callable e (List.assoc ml scope)
    | Var { def = Some p; _ } -> callees := (p, e) :: !callees
    | Var { nli = Some vi; _ } -> nli_item e vi
    | Var { ml = "neg"; path = []; _ } -> ()
    | Var _ -> not_callable e "an unknown name"
    | Field _ -> not_callable e "a field read"
    | Lambda _ -> not_callable e "a local lambda"
    | _ -> not_callable e "a computed expression"
  in
  (* a function value the code passes on (an argument, a let right-hand side, a constructor
     payload, a record field): only a static name is known *)
  let passed scope (x : Tast.expr) =
    if is_arrow x.ty then
      let reject what = set partial (Printf.sprintf "%s; `%s` is %s" pass_whitelist (text x) what) in
      match x.e with
      | Var { lemma = true; _ } -> ()
      | Var { ml; _ } when List.mem_assoc ml scope -> reject (List.assoc ml scope)
      | Var { def = Some p; _ } -> callees := (p, x) :: !callees
      | Var { nli = Some vi; _ } -> nli_item x vi
      | Var _ -> reject "an unknown name"
      | Lambda _ -> reject "a local lambda"
      | Field _ -> reject "a field read"
      | App _ -> reject "an application result"
      | _ -> reject "a computed function"
  in
  let add scope kind xs = List.map (fun x -> (x, kind)) xs @ scope in
  let local = "a local binding" in
  let rec go scope (e : Tast.expr) =
    match e.e with
    | App (h, args) ->
        callable scope h;
        (match h.e with Var _ -> () | _ -> go scope h);
        List.iter (passed scope) args;
        List.iter (go scope) args
    | Ctor { args; _ } -> List.iter (passed scope) args; List.iter (go scope) args
    | Record (fs, _) -> List.iter (fun (_, x) -> passed scope x) fs; List.iter (fun (_, x) -> go scope x) fs
    | Update (x, fs, _) -> go scope x; List.iter (fun (_, y) -> passed scope y) fs; List.iter (fun (_, y) -> go scope y) fs
    | Tuple xs | List xs -> List.iter (passed scope) xs; List.iter (go scope) xs
    | Var { ml; path = []; _ } when List.mem_assoc ml scope && contains_arrow typedefs e.ty && not (is_arrow e.ty) -> binder ml e.ty
    | Var _ when is_arrow e.ty -> callable scope e
    (* a reference (a global val, a signature or functor value, an opened name) to data that holds
       functions: only a whitelisted static head may be used, as a head or an argument *)
    | Var _ when contains_arrow typedefs e.ty -> set partial (Printf.sprintf "%s: `%s` has type `%s`" ref_whitelist (text e) (Ty.to_string e.ty))
    | Var _ -> ()
    | Field (x, _, _, _) when is_arrow e.ty -> not_callable e "a field read"; go scope x
    | Todo _ -> set partial "reaches a (todo ..)"
    | Set (a, b) | SetField (a, _, b, _) -> set impure "writes mutable state"; go scope a; go scope b
    | Parallel _ -> set impure "runs a parallel block"; List.iter (go scope) (children e)
    | Deref { e = Var { def = Some p; _ }; _ } -> set impure (Printf.sprintf "reads the global mutable `%s`" (String.concat "." p))
    | Deref x -> set impure "reads mutable state"; go scope x
    | Let (bs, b) ->
        let scope' = List.fold_left (fun sc (p, x) -> passed sc x; go sc x; pat_binder p x.ty; add sc local (pat_vars p)) scope bs in
        go scope' b
    | LetQ { binds; body; _ } ->
        let scope' = List.fold_left (fun sc (p, x, _) -> go sc x; add sc local (pat_vars p)) scope binds in
        go scope' body
    | Match (sc, cls) ->
        go scope sc;
        List.iter
          (fun (c : Tast.clause) ->
            pat_binder c.pat sc.ty;
            let scope' = add scope local (pat_vars c.pat) in
            Option.iter (go scope') c.guard;
            go scope' c.body)
          cls
    | Lambda (ps, b) ->
        List.iter (fun (x, t) -> binder x t) ps;
        go (add scope local (List.map fst ps)) b
    | Letrec (fs, b) ->
        List.iter (fun (n, _, _, (x : Tast.expr)) -> binder n x.ty) fs;
        let scope' = add scope local (List.map (fun (n, _, _, _) -> n) fs) in
        List.iter (fun (_, ps, _, x) -> List.iter (fun (y, t) -> binder y t) ps; go (add scope' local (List.map fst ps)) x) fs;
        go scope' b
    | _ -> List.iter (go scope) (children e)
  in
  List.iter (fun (x, t) -> binder x t) params;
  go (List.map (fun (x, _) -> (x, "a parameter")) params) body;
  (!partial, !impure, List.rev !callees)

let check_lemma_fn ?on_nli ~report ~src defs (file : Tast.file) mp (f : Tast.fn) =
  let span, path = fn_site f in
  let partial_attr = List.exists (function Ast.Partial _ -> true | _ -> false) f.attrs in
  (* breadth-first over the user definitions the lemma reaches; the first fault of each kind *)
  let seen = Hashtbl.create 16 in
  Hashtbl.replace seen (mp @ [ f.name ]) ();
  let partial = ref None and impure = ref None in
  let name = f.name in
  let path_of c = String.concat " → " (List.rev c) in
  (* a whitelist reason is the message itself (with where it was found); another reads after the
     lemma's name *)
  let note r chain why =
    if !r = None then
      r :=
        Some
          (if String.starts_with ~prefix:"a lemma may " why then why ^ (match chain with [] -> "" | c -> Printf.sprintf " (in `%s`)" (path_of c))
           else Printf.sprintf "`%s` %s%s" name why (match chain with [] -> "" | c -> Printf.sprintf " through `%s`" (path_of c)))
  in
  let msg kind why = if String.starts_with ~prefix:"a lemma may " why then why else Printf.sprintf "a lemma must be %s: %s" kind why in
  let rec bfs = function
    | [] -> ()
    | (body, params, chain) :: rest ->
        let p, i, callees = body_faults ~src ~typedefs:file.typedefs ?on_nli ~params body in
        Option.iter (note partial chain) p;
        Option.iter (note impure chain) i;
        let next =
          List.filter_map
            (fun (q, (e : Tast.expr)) ->
              let qn = String.concat "." q in
              match List.assoc_opt q defs with
              | _ when Hashtbl.mem seen q -> None
              | Some (RFn g) ->
                  Hashtbl.replace seen q ();
                  if List.exists (function Ast.Partial _ -> true | _ -> false) g.attrs then (
                    note partial chain (Printf.sprintf "reaches the partial `%s`" qn);
                    None)
                  else if Tast.is_lemma g then None
                  else Some (g.body, g.params, qn :: chain)
              | Some (RVal _) ->
                  note partial chain (Printf.sprintf "%s; `%s` is a val" whitelist (Option.value (source_text src e.loc) ~default:qn));
                  None
              | None ->
                  note partial chain (Printf.sprintf "%s; `%s` is a signature value" whitelist (Option.value (source_text src e.loc) ~default:qn));
                  None)
            callees
        in
        bfs (rest @ next)
  in
  bfs [ (f.body, f.params, []) ];
  (match (partial_attr, !partial) with
  | true, _ ->
      report
        (Diag.make ~code:"total/lemma-partial" ~span ~path
           ~fixes:[ hint "remove (partial ..) and prove the lemma by structural recursion or (decreases e)" ]
           "a lemma must be total")
  | false, Some why ->
      report
        (Diag.make ~code:"total/lemma-partial" ~span ~path
           ~fixes:
             [ hint
                 (if String.starts_with ~prefix:bind_whitelist why || String.starts_with ~prefix:ref_whitelist why then
                    "a lemma states facts about first-order values; pass a top-level fn or a (pure) prelude item by name"
                  else "call only top-level fns, lemmas and (pure) prelude items; bind other values as arguments") ]
           (msg "total" why))
  | false, None -> ());
  let impure_param = List.find_opt (fun (_, t) -> impure_ty file.typedefs t) f.params in
  match (impure_param, !impure) with
  | None, None -> ()
  | Some (x, _), _ ->
      report
        (Diag.make ~code:"total/lemma-impure" ~span ~path
           ~fixes:[ hint (Printf.sprintf "parameter `%s` has a capability or mutable type; a lemma states facts about values" (strip_mark x)) ]
           "a lemma must be pure")
  | None, Some why ->
      report
        (Diag.make ~code:"total/lemma-impure" ~span ~path
           ~fixes:[ hint "call only top-level fns, lemmas and (pure) prelude items" ]
           (msg "pure" why))

let rec check_lemmas ~report ~src defs file mp tops =
  List.iter
    (function
      | Tast.TFn fns ->
          List.iter
            (fun (f : Tast.fn) ->
              let inl = Tast.is_lemma f in
              if inl then check_lemma_fn ~report ~src defs file mp f;
              check_lemma_calls ~report ~src ~inl f.body;
              (* a contract is a predicate, never a statement context *)
              List.iter (fun (_, c) -> check_lemma_calls ~pred:true ~report ~src ~inl:false c) f.contracts)
            fns
      | TMeasure f -> check_lemma_calls ~report ~src ~inl:false f.body
      | TVal { body; _ } | TTest (_, body) | TTestIo (_, body) -> check_lemma_calls ~report ~src ~inl:false body
      | TProperty { body; binds; _ } ->
          check_lemma_calls ~report ~src ~inl:false body;
          List.iter (fun (_, b) -> check_lemma_calls ~report ~src ~inl:false b) binds
      | TModule { name; body; _ } | TFunctor { name; body; _ } -> check_lemmas ~report ~src defs file (mp @ [ name ]) body
      | _ -> ())
    tops

let check_file ?src ~report (f : Tast.file) =
  outer_cache := [];
  vars_cache := [];
  let decls = all_fns [] f.tops in
  check_tops ~report decls [] f.tops;
  check_lemmas ~report ~src (reach_defs [] f.tops) f [] f.tops

let lemma_nli_uses (f : Tast.file) =
  let acc = ref [] in
  let on_nli (e : Tast.expr) (vi : Env.value_info) = acc := (e, vi) :: !acc in
  let defs = reach_defs [] f.tops in
  let rec walk mp = function
    | Tast.TFn fns -> List.iter (fun (g : Tast.fn) -> if Tast.is_lemma g then check_lemma_fn ~on_nli ~report:ignore ~src:None defs f mp g) fns
    | TModule { name; body; _ } | TFunctor { name; body; _ } -> List.iter (walk (mp @ [ name ])) body
    | _ -> ()
  in
  List.iter (walk []) f.tops;
  List.rev !acc

(* ---------- audit (04 §2 rule 3) ---------- *)

let qualified mp n = String.concat "." (mp @ [ n ])

(* Every fn and val body of the file with its module path (outermost first); test and property
   bodies are not part of the graph. *)
let rec body_decls mp tops =
  List.concat_map
    (function
      | Tast.TMeasure f -> [ (mp, f.name, f.ml, Instrument.contracts f) ]
      | Tast.TFn fns -> List.map (fun (f : Tast.fn) -> (mp, f.name, f.ml, Instrument.contracts f)) fns
      | TVal { name; ml; body; _ } -> [ (mp, name, ml, body) ]
      | TModule { name; body; _ } | TFunctor { name; body; _ } -> body_decls (mp @ [ name ]) body
      | _ -> [])
    tops

(* A prelude value by its module path and OCaml name: its qualified nl name and whether it is (partial). *)
let prelude_ref path ml =
  let rec descend (m : Env.modenv) = function
    | [] -> Some m
    | s :: rest -> Option.bind (Hashtbl.find_opt m.modules s) (fun m -> descend m rest)
  in
  Option.bind (descend (Env.prelude ()) path) (fun m ->
      Hashtbl.fold
        (fun n (vi : Env.value_info) acc ->
          if vi.ml_name = ml && acc = None then Some (qualified path n, List.mem Nli.Partial vi.attrs) else acc)
        m.values None)

(* The use of a variable as the node it names: an unqualified name resolves to the innermost
   enclosing module declaring it; a qualified one to a module whose path ends with the qualifier;
   otherwise a prelude item. (name, is a (partial) interop item) *)
let resolve decls mp path ml =
  let user =
    if path = [] then
      let rec up m =
        match List.find_opt (fun (m', _, ml', _) -> m' = m && ml' = ml) decls with
        | Some (m', n, _, _) -> Some (qualified m' n)
        | None -> if m = [] then None else up (drop_last m)
      in
      up mp
    else
      List.find_map (fun (m', n, ml', _) -> if ml' = ml && is_suffix path m' then Some (qualified m' n) else None) decls
  in
  match user with
  | Some n -> Some (n, false)
  | None -> if path = [] then None else prelude_ref path ml

(* (node, [(callee, use span, interop partial?)]) in file order *)
let uses (f : Tast.file) =
  let decls = body_decls [] f.tops in
  List.map
    (fun (mp, n, _, body) ->
      let acc = ref [] in
      Infer.iter_expr
        (fun (e : Tast.expr) ->
          match e.e with
          | Var { ml; path; _ } -> (
              match resolve decls mp path ml with Some (c, ip) -> acc := (c, (e.loc, e.path), ip) :: !acc | None -> ())
          | _ -> ())
        body;
      (qualified mp n, List.rev !acc))
    decls

let call_graph (f : Tast.file) =
  List.sort compare
    (List.map (fun (n, us) -> (n, List.sort_uniq compare (List.map (fun (c, _, _) -> c) us))) (uses f))

let interop_partials (f : Tast.file) =
  let h = Hashtbl.create 8 in
  List.iter
    (fun (_, us) ->
      List.iter
        (fun (c, ((sp : Loc.span), _ as site), ip) ->
          if ip then
            match Hashtbl.find_opt h c with
            | Some ((s : Loc.span), _) when s.start.off <= sp.start.off -> ()
            | _ -> Hashtbl.replace h c site)
        us)
    (uses f);
  List.sort compare (Hashtbl.fold (fun c (sp, path) acc -> (c, sp, path) :: acc) h [])

(* the nodes (other than [name]) that reach [name] in the graph, sorted *)
let callers g name =
  let reaches = Hashtbl.create 16 in
  Hashtbl.replace reaches name ();
  let rec fix () =
    let changed = ref false in
    List.iter
      (fun (n, cs) ->
        if (not (Hashtbl.mem reaches n)) && List.exists (Hashtbl.mem reaches) cs then (
          Hashtbl.replace reaches n ();
          changed := true))
      g;
    if !changed then fix ()
  in
  fix ();
  List.sort compare (List.filter (fun n -> n <> name && Hashtbl.mem reaches n) (List.map fst g))

(* the roots and every node of [call_graph f] they reach, sorted (the lemma report's reachability) *)
let reachable (f : Tast.file) roots =
  let g = call_graph f in
  let seen = Hashtbl.create 16 in
  let rec visit n =
    if not (Hashtbl.mem seen n) then (
      Hashtbl.replace seen n ();
      match List.assoc_opt n g with Some cs -> List.iter (fun c -> if List.mem_assoc c g then visit c) cs | None -> ())
  in
  List.iter visit roots;
  List.sort compare (Hashtbl.fold (fun n () acc -> n :: acc) seen [])

let partials (core : Ast.top list) =
  let rec go mp tops =
    List.concat_map
      (fun (t : Ast.top) ->
        match t.t with
        | Fn { name; attrs; _ } ->
            List.filter_map (function Ast.Partial r -> Some (qualified mp name.name, t.loc, t.path, r) | _ -> None) attrs
        | Module { name; body; _ } | Functor { name; body; _ } -> go (mp @ [ name.name ]) body
        | _ -> [])
      tops
  in
  List.sort compare (go [] core)
