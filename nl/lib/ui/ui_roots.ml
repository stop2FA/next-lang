(* The roots of a Ui program. See ui_roots.mli. *)

open Tast

type role = Init | Update | View | Subs

type root = {
  role : role;
  call : expr;
  arg : expr;
  fns : string list;
  lambda : int list option;
  action : Ty.t option;
  captures : (string * expr) list;
}

let make_ml = "Nl_rt.Ui.make"

let qualified p = String.concat "." p

let rec bodies_of acc tops =
  List.fold_left
    (fun acc t ->
      match t with
      | TFn fs -> List.fold_left (fun acc (fn : fn) -> List.rev_append (fn.body :: List.map snd fn.contracts) acc) acc fs
      | TMeasure fn -> fn.body :: acc
      | TVal { body; _ } -> body :: acc
      | TTest (_, body) | TTestIo (_, body) -> body :: acc
      | TProperty p -> List.rev_append (List.map snd p.binds @ [ p.body ]) acc
      | TModule { body; _ } | TFunctor { body; _ } -> bodies_of acc body
      | TPred _ | TQualifier _ | TInvariant _ | TType _ | TModuleApp _ | TSig _ | TOpen _ -> acc)
    acc tops

let bodies (f : file) = List.rev (bodies_of [] f.tops)

let is_make (e : expr) = match e.e with Var { nli = Some { origin = `Prelude; ml_name; _ }; _ } -> ml_name = make_ml | _ -> false

let defs_in (e : expr) =
  let acc = ref [] in
  Infer.iter_expr (fun (x : expr) -> match x.e with Var { def = Some p; _ } -> acc := qualified p :: !acc | _ -> ()) e;
  List.sort_uniq compare !acc

let action_of (t : Ty.t) =
  match Ty.repr t with
  | Ty.TArrow (_, _, b) -> ( match Ty.repr b with Ty.TArrow (_, a, _) -> Some a | _ -> None)
  | _ -> None

let fn_typed (a : expr) = match Ty.repr a.ty with Ty.TArrow _ -> true | _ -> false
let top_name (a : expr) = match a.e with Var { def = Some p; _ } -> Some (qualified p) | _ -> None

let rec pat_vars (p : pat) =
  match p with
  | PWild | PLit _ -> []
  | PVar x -> [ x ]
  | PCtor (_, ps, _, _, _) | PList ps | PTuple ps | POr ps -> List.concat_map pat_vars ps
  | PCons (a, b) -> pat_vars a @ pat_vars b
  | PRecord (fs, _) -> List.map (fun (_, x, _) -> x) fs
  | PAs (p, x) -> x :: pat_vars p

(* the locals a lambda reads but does not bind, each with its first occurrence (by name: locals are
   marked, so an inner binder rarely shares an outer name; one that does hides the outer, erring quiet) *)
let free_locals (lam : expr) =
  let bound = Hashtbl.create 8 and used = ref [] in
  Infer.iter_expr
    (fun (x : expr) ->
      let bind = List.iter (fun n -> Hashtbl.replace bound n ()) in
      match x.e with
      | Var { def = None; nli = None; ml; _ } -> if not (List.mem_assoc ml !used) then used := (ml, x) :: !used
      | Lambda (ps, _) -> bind (List.map fst ps)
      | Let (bs, _) -> List.iter (fun (p, _) -> bind (pat_vars p)) bs
      | LetQ { binds; _ } -> List.iter (fun (p, _, _) -> bind (pat_vars p)) binds
      | Letrec (fs, _) -> List.iter (fun (n, ps, _, _) -> bind (n :: List.map fst ps)) fs
      | Match (_, cls) -> List.iter (fun (c : clause) -> bind (pat_vars c.pat)) cls
      | Parallel { binds; _ } -> bind (List.map fst binds)
      | _ -> ())
    lam;
  List.rev (List.filter (fun (n, _) -> not (Hashtbl.mem bound n)) !used)

let root_of call role (arg : expr) =
  let mk fns lambda captures =
    Some { role; call; arg; fns; lambda; action = (if role = Update then action_of arg.ty else None); captures }
  in
  match arg.e with
  | Lambda _ -> mk (defs_in arg) (Some arg.path) (free_locals arg)
  | Var { def = Some p; _ } -> mk [ qualified p ] None []
  | App ({ e = Var { def = Some p; _ }; _ }, args) ->
      (* a top-level fn passed to the partial is reached too *)
      let named = List.filter_map (fun a -> if fn_typed a then top_name a else None) args in
      mk (List.sort_uniq compare (qualified p :: named)) None (List.mapi (fun i a -> ("#" ^ string_of_int (i + 1), a)) args)
  | _ -> None

(* the lints cannot see all of the argument: not a lambda, a top-level name or a partial
   application of one, or a partial passed a function that is not a top-level name *)
let opaque (arg : expr) =
  match arg.e with
  | Lambda _ | Var { def = Some _; _ } -> false
  | App ({ e = Var { def = Some _; _ }; _ }, args) -> List.exists (fun a -> fn_typed a && top_name a = None) args
  | _ -> true

let unseen (call : expr) =
  match call.e with
  | App (h, args) when is_make h ->
      List.concat
        (List.mapi (fun i a -> match List.nth_opt [ Init; Update; View; Subs ] i with Some r when r <> Init && opaque a -> [ (r, a) ] | _ -> []) args)
  | _ -> []

let compute (f : file) =
  let acc = ref [] in
  List.iter
    (Infer.iter_expr (fun (e : expr) ->
         match e.e with
         | App (h, args) when is_make h ->
             List.iteri
               (fun i a ->
                 match List.nth_opt [ Init; Update; View; Subs ] i with
                 | Some role -> Option.iter (fun r -> acc := r :: !acc) (root_of e role a)
                 | None -> ())
               args
         | _ -> ()))
    (bodies f);
  List.rev !acc

(* the last file's roots, keyed physically (an immutable pair swapped in one write, as Lint.last) *)
let last : (file * root list) option ref = ref None

let roots (f : file) =
  match !last with
  | Some (f', rs) when f' == f -> rs
  | _ ->
      let rs = compute f in
      last := Some (f, rs);
      rs

let in_roles roles = List.filter (fun r -> List.mem r.role roles)

let compute_reached f roles = Total.reachable f (List.sort_uniq compare (List.concat_map (fun r -> r.fns) (in_roles roles (roots f))))

(* memoised per file (physically) and role list: the lints ask once per node *)
let last_reached : (file * (role list * string list) list) option ref = ref None

let reached f roles =
  let known = match !last_reached with Some (f', m) when f' == f -> m | _ -> [] in
  match List.assoc_opt roles known with
  | Some r -> r
  | None ->
      let r = compute_reached f roles in
      last_reached := Some (f, (roles, r) :: known);
      r

let rec is_prefix p q = match (p, q) with [], _ -> true | x :: p', y :: q' -> x = y && is_prefix p' q' | _ -> false

let inside f roles ~carrier ~path =
  List.mem (qualified carrier) (reached f roles)
  || List.exists (fun r -> match r.lambda with Some lp -> is_prefix lp path | None -> false) (in_roles roles (roots f))

(* the type paths a resolved type mentions *)
let rec ty_paths (t : Ty.t) acc =
  match Ty.repr t with
  | Ty.TCon (p, args) -> List.fold_left (fun a x -> ty_paths x a) (p :: acc) args
  | TTuple ts -> List.fold_left (fun a x -> ty_paths x a) acc ts
  | TArrow (_, a, b) -> ty_paths b (ty_paths a acc)
  | TRow r -> List.fold_left (fun a (_, p) -> match p with Some p -> ty_paths p a | None -> a) acc (Ty.view_row r).tags
  | TVar _ -> acc

let rec ast_paths (t : Ast.ty) acc =
  match t with
  | Ast.TName (mp, n, args) -> List.fold_left (fun a x -> ast_paths x a) ({ Ty.modpath = mp; name = n } :: acc) args
  | TVar _ -> acc
  | TTuple ts -> List.fold_left (fun a x -> ast_paths x a) acc ts
  | TArrow (ps, r) -> ast_paths r (List.fold_left (fun a (_, x) -> ast_paths x a) acc ps)
  | TRefine (_, x, _) | TSendable x -> ast_paths x acc
  | TResult (x, Ast.RowType y) -> ast_paths y (ast_paths x acc)
  | TResult (x, Row rs) -> List.fold_left (fun a (_, ts) -> List.fold_left (fun a x -> ast_paths x a) a ts) (ast_paths x acc) rs

let compute_action_types (f : file) decl_of =
  let own p = List.find_opt (fun (d : typedef) -> d.dpath = p) f.typedefs in
  let imported (p : Ty.path) = List.exists (fun (i : import) -> is_prefix (String.split_on_char '.' i.imodule) p.modpath) f.imports in
  let is_variant p = match decl_of p with Some (Ast.Variant _) -> true | _ -> false in
  (* the payload type paths of a user variant; None for a prelude or non-variant path *)
  let payloads (p : Ty.path) =
    match own p with
    | Some { ddef = `Variant cs; _ } when is_variant p -> Some (List.fold_left (fun a (_, ts) -> List.fold_left (fun a t -> ty_paths t a) a ts) [] cs)
    | Some _ -> None
    | None when imported p -> (
        match decl_of p with
        | Some (Ast.Variant (cs, inl)) ->
            let ws =
              List.fold_left (fun a (_, ts) -> List.fold_left (fun a t -> ast_paths t a) a ts) [] cs
              |> fun a -> List.fold_left (fun a (_, fs) -> List.fold_left (fun a (fl : Ast.field) -> ast_paths fl.fty a) a fs) a inl
            in
            (* a name written in an .nli is relative to its module *)
            Some (List.map (fun (q : Ty.path) -> if decl_of q <> None && imported q then q else { q with modpath = p.modpath @ q.modpath }) ws)
        | _ -> None)
    | None -> None
  in
  let seen = Hashtbl.create 8 in
  let rec visit ~head p =
    if not (Hashtbl.mem seen p) then
      match payloads p with
      | Some qs ->
          Hashtbl.replace seen p ();
          List.iter (visit ~head:false) qs
      | None -> if head then Hashtbl.replace seen p ()
  in
  List.iter
    (fun r -> match Option.map Ty.repr r.action with Some (Ty.TCon (p, _)) -> visit ~head:true p | _ -> ())
    (roots f);
  List.sort compare (Hashtbl.fold (fun p () acc -> p :: acc) seen [])

(* memoised per file (physically): [decl_of] is derived from the file, so one file has one answer *)
let last_actions : (file * Ty.path list) option ref = ref None

let action_types (f : file) decl_of =
  match !last_actions with
  | Some (f', ps) when f' == f -> ps
  | _ ->
      let ps = compute_action_types f decl_of in
      last_actions := Some (f, ps);
      ps

(* a capability or mutable type: {!Total.impure_ty}, or head [Hashtbl.t], [Buffer.t] or [Ui.env] *)
let mutable_ty (f : file) ty =
  Total.impure_ty f.typedefs ty
  ||
  match Ty.repr ty with
  | Ty.TCon ({ modpath = [ ("Hashtbl" | "Buffer") ]; name = "t" }, _) | Ty.TCon ({ modpath = [ "Ui" ]; name = "env" }, _) -> true
  | _ -> false

let global_mutable (f : file) path =
  let rec find mp tops =
    List.find_map
      (function
        | TVal { name; ty; _ } when mp @ [ name ] = path -> Some ty
        | TModule { name; body; _ } | TFunctor { name; body; _ } -> find (mp @ [ name ]) body
        | _ -> None)
      tops
  in
  match find [] f.tops with None -> false | Some ty -> mutable_ty f ty
