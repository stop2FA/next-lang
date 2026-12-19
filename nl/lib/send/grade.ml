(* Grade signatures (spec 07 §2.2, §2.3, §8). See grade.mli. *)

type rule = G_local | G_mut | G_arrow | G_var | G_sig
type grade = Sendable | Local of rule * string
type tsig = Tlocal of rule | Flows of int list

let rule_name = function G_local -> "G-Local" | G_mut -> "G-Mut" | G_arrow -> "G-Arrow" | G_var -> "G-Var" | G_sig -> "G-Sig"

(* A declaration to grade: its parameter ids and either its field / constructor-argument types
   (with whether any field is mutable) or a fixed signature. [home] is its module path: the
   [inside] its fields are graded from. *)
type body =
  | Fields of Mty.t list * bool
  | Fixed of tsig
  | Gfields of ((int * string) list * Mty.t list option * Mty.t list) list
      (* a GADT, per constructor: its own variables (id, written name), its result indices over
         them (None: not one per head parameter), its argument types *)
type decl = { dpath : Ty.path; home : string list; params : int list; body : body }

type env = {
  table : (Ty.path, tsig) Hashtbl.t;  (* every declaration at the fixpoint *)
  sealed : (Ty.path, string list * tsig) Hashtbl.t;  (* sig-abstract: the sealing module, the declared grade *)
}

let row_path : Ty.path = { modpath = []; name = "$row" }
let all_params n = Flows (List.init n Fun.id)

let builtin (p : Ty.path) =
  if p.modpath <> [] then None
  else
    match p.name with
    | "int" | "float" | "bool" | "char" | "string" | "unit" | "atomic" | "mutex" | "domain_local" -> Some (Flows [])
    | "list" | "option" | "iarray" -> Some (Flows [ 0 ])
    | "result" -> Some (Flows [ 0; 1 ])
    | "ref" | "array" -> Some (Tlocal G_local)
    | _ -> None

let rec is_prefix pre l = match (pre, l) with [], _ -> true | x :: p, y :: l -> x = y && is_prefix p l | _ -> false

let lookup env ~inside p =
  match builtin p with
  | Some t -> t
  | None -> (
      match Hashtbl.find_opt env.sealed p with
      | Some (m, declared) when not (is_prefix m inside) -> declared
      | _ -> Option.value (Hashtbl.find_opt env.table p) ~default:(Tlocal G_local))

(* ---------- evaluation ---------- *)

(* A grade under evaluation: local (the first component found, left to right) or the parameter
   indices that flow. *)
type acc = L of rule * string | F of int list

let join a b =
  match (a, b) with
  | L _, _ -> a
  | F _, L _ -> b
  | F xs, F ys -> F (List.sort_uniq compare (xs @ ys))

let rec eval ?(flagged = []) env ~inside ~var (m : Mty.t) : acc =
  let eval = eval ~flagged in
  let all ts = List.fold_left (fun acc t -> join acc (eval env ~inside ~var t)) (F []) ts in
  match m with
  | Var (id, fl) -> var id fl
  | Arrow (Sendable, _, _) -> F []
  | Arrow (Local, _, _) -> L (G_arrow, Mty.to_string m)
  | Tuple ts -> all ts
  | Con (p, args) when p = row_path -> all args
  | Con (p, []) when Ty.is_abstract p -> (
      (* a locally abstract constant (or an arm-local one) stands for the annotation's variable:
         G-Var, local, unless the enclosing fn writes it (sendable a) ([flagged]) *)
      match Mty.abstract_id p with
      | Some id when List.mem id flagged && not (Ty.is_arm_local p) -> F []
      | _ -> L (G_var, p.name))
  | Con (p, []) when Mty.is_index_var p ->
      (* a GADT constructor variable that occurs in an index other than through grade-reflecting
         constructors: local *)
      L (G_local, p.name)
  | Con (p, args) -> (
      match lookup env ~inside p with
      | Tlocal r -> L (r, Mty.to_string m)
      | Flows is -> all (List.filter_map (List.nth_opt args) is))

let of_mty ?flagged env ~inside ~rigid m =
  let var id fl = if (not fl) && List.mem id rigid then L (G_var, Mty.to_string (Var (id, false))) else F [] in
  match eval ?flagged env ~inside ~var m with L (r, s) -> Local (r, s) | F _ -> Sendable

let tsig env ~inside p = lookup env ~inside p

(* ---------- .nli declarations ---------- *)

(* A written .nli type to Mty, names resolved as [Env.convert_ty] does: a builtin, a type the same
   .nli declares (under [modpath]; a bare lowercase name parses as a [TVar] and is that type when
   declared), else the path as written. Type parameters by name: a name in the declaration's
   parameter list [params] is the parameter even when a type of that name is declared (the
   parameter shadows it, as in OCaml's [type 'conn wrap = W of 'conn]). *)
let rec of_ast ~params ~resolve ~named ~var (t : Ast.ty) : Mty.t =
  let go = of_ast ~params ~resolve ~named ~var in
  match t with
  | TName (mp, n, args) -> Con (resolve mp n, List.map go args)
  | TVar s when List.mem s params -> Var (var s, false)
  | TVar s -> ( match named s with Some p -> Con (p, []) | None -> Var (var s, false))
  | TTuple ts -> Tuple (List.map go ts)
  | TArrow (ps, r) -> Arrow (Local, List.map (fun (_, t) -> go t) ps, go r)
  | TRefine (_, t, _) -> go t
  | TSendable t -> (
      match go t with Arrow (_, ps, r) -> Arrow (Sendable, ps, r) | Var (id, _) -> Var (id, true) | m -> m)
  | TResult (t, RowType e) -> Con ({ modpath = []; name = "result" }, [ go t; go e ])
  | TResult (t, Row tags) ->
      let payload = function [] -> None | [ t ] -> Some (go t) | ts -> Some (Tuple (List.map go ts)) in
      Con ({ modpath = []; name = "result" }, [ go t; Con (row_path, List.filter_map (fun (_, ts) -> payload ts) tags) ])

(* G-Data for a GADT: a constructor variable is graded from the type parameters whose result index is
   that variable or contains it only under grade-reflecting constructors (tuple, error row, a type at a
   parameter its signature flows: list, option, iarray, result, a user type's [Flows]); any other
   occurrence (under atomic, mutex, domain_local, Par.promise, an arrow, a non-flowing parameter or a
   local type) makes it local. Indices are not values. A variable no index mentions would be an
   existential, which 03 §4.4 rejects before this pass. [lookup_ix] gives the grade signatures the
   indices are read against. *)
type occ = No | Refl | Bad

let occ_join a b = match (a, b) with Bad, _ | _, Bad -> Bad | Refl, _ | _, Refl -> Refl | No, No -> No

let rec mentions id : Mty.t -> bool = function
  | Var (j, _) -> j = id
  | Con (_, ts) | Tuple ts -> List.exists (mentions id) ts
  | Arrow (_, ps, r) -> List.exists (mentions id) (r :: ps)

let non_reflecting (p : Ty.path) =
  match (p.modpath, p.name) with [], ("atomic" | "mutex" | "domain_local") | [ "Par" ], "promise" -> true | _ -> false

let rec reflect lookup_ix id (m : Mty.t) =
  let bad_if t = if mentions id t then Bad else No in
  let all ts = List.fold_left (fun acc t -> occ_join acc (reflect lookup_ix id t)) No ts in
  match m with
  | Var (j, _) -> if j = id then Refl else No
  | Tuple ts -> all ts
  | Arrow _ -> bad_if m
  | Con (p, ts) when p = row_path -> all ts
  | Con (p, _) when non_reflecting p -> bad_if m
  | Con (p, ts) -> (
      match lookup_ix p with
      | Tlocal _ -> bad_if m
      | Flows is ->
          List.fold_left occ_join No (List.mapi (fun i t -> if List.mem i is then reflect lookup_ix id t else bad_if t) ts))

(* the constructor's arguments with each own variable replaced by the head parameter(s) it is graded
   from (several: a tuple of them, which grades as their join), or by the local sentinel *)
let gadt_args lookup_ix ~params (vars, ixs, args) =
  let s =
    List.filter_map
      (fun (id, name) ->
        let sentinel = Some (id, Mty.index_var name) in
        match ixs with
        | None -> sentinel
        | Some ixs ->
            let occs = List.map (reflect lookup_ix id) ixs in
            if List.mem Bad occs then sentinel
            else
              match List.concat (List.map2 (fun o p -> if o = Refl then [ Mty.Var (p, false) ] else []) occs params) with
              | [] -> None
              | [ h ] -> Some (id, h)
              | hs -> Some (id, Mty.Tuple hs))
      vars
  in
  List.map (Mty.subst s) args

let rec ty_ids (t : Ty.t) =
  match Ty.repr t with
  | TVar { contents = Unbound (id, _) } -> [ id ]
  | TVar { contents = Link t } -> ty_ids t
  | TCon (_, ts) | TTuple ts -> List.concat_map ty_ids ts
  | TArrow (_, a, r) -> ty_ids a @ ty_ids r
  | TRow r -> List.concat_map (fun (_, p) -> match p with Some t -> ty_ids t | None -> []) (Ty.view_row r).tags

let def_body ~params ~resolve ~named ~var (def : Ast.tydef) =
  let conv = of_ast ~params ~resolve ~named ~var in
  match def with
  | Variant (cs, _) -> Fields (List.concat_map (fun (_, ts) -> List.map conv ts) cs, false)
  | Record fs -> Fields (List.map (fun (f : Ast.field) -> conv f.fty) fs, List.exists (fun (f : Ast.field) -> f.fmutable) fs)
  | Alias t -> Fields ([ conv t ], false)
  | Gadt gs ->
      Gfields
        (List.map
           (fun (g : Ast.gctor) ->
             (* the gctor's own variables: fresh ids per name (constructor variables are per
                constructor, 03 §4.4) *)
             let own = ref [] in
             let gvar s =
               match List.assoc_opt s !own with
               | Some id -> id
               | None ->
                   let id = Ty.fresh_id () in
                   own := (s, id) :: !own;
                   id
             in
             let gconv = of_ast ~params:[] ~resolve ~named ~var:gvar in
             let ixs =
               match g.gresult with
               | TName (_, _, ts) when List.length ts = List.length params -> Some (List.map gconv ts)
               | _ -> None
             in
             let args = List.map (fun (_, t) -> gconv t) g.gargs in
             (List.rev_map (fun (s, id) -> (id, s)) !own, ixs, args))
           gs)

let param_vars params =
  let ids = List.map (fun s -> (s, Ty.fresh_id ())) params in
  let var s = match List.assoc_opt s ids with Some id -> id | None -> Ty.fresh_id () in
  (List.map snd ids, var)

let nli_decls ~modpath (items : Nli.item list) : decl list =
  let declared = Env.nli_declared items in
  let resolve mp n : Ty.path =
    if mp = [] && List.mem n Env.builtin_types then { modpath = []; name = n }
    else if List.mem (mp @ [ n ]) declared then { modpath = modpath @ mp; name = n }
    else { modpath = mp; name = n }
  in
  let named n = if List.mem [ n ] declared then Some { Ty.modpath; name = n } else None in
  List.filter_map
    (function
      | Nli.NType { name; params; def; attrs; _ } ->
          let pre, n = Env.split_dotted name in
          let ids, var = param_vars params in
          let body =
            match def with
            | None -> Fixed (if List.mem Nli.Sendable attrs then all_params (List.length params) else Tlocal G_local)
            | Some d -> def_body ~params ~resolve ~named ~var d
          in
          Some { dpath = { modpath = modpath @ pre; name = n }; home = modpath @ pre; params = ids; body }
      | NVal _ -> None)
    items

let prelude_decls =
  lazy
    (List.concat_map
       (fun (mname, src) ->
         match Nli.parse ~prelude:true ~file:(mname ^ ".nli") src with
         | Ok items -> nli_decls ~modpath:(if mname = "" then [] else [ mname ]) items
         | Error _ -> [])
       Nli.prelude_files)

let warm_prelude () = ignore (Lazy.force prelude_decls)

(* ---------- the file's declarations ---------- *)

(* The written declarations by path, the sig sealings, and the functor parameters' types. *)
let walk (f : Tast.file) =
  let written : (Ty.path, Ast.tydecl) Hashtbl.t = Hashtbl.create 16 in
  let sealed = Hashtbl.create 8 in
  let fixed = ref [] in
  let functors : (string list, Ast.tydecl list * Tast.sig_item list option) Hashtbl.t = Hashtbl.create 4 in
  let seal m = function
    | Some items ->
        List.iter
          (function
            | Tast.SigType (n, ar, None, s, _) ->
                Hashtbl.replace sealed { Ty.modpath = m; name = n } (m, if s.Ast.tsendable then all_params ar else Tlocal G_sig)
            | _ -> ())
          items
    | None -> ()
  in
  let rec decls_of mp (tops : Tast.top list) =
    List.concat_map
      (function
        | Tast.TType ds -> List.map (fun (d : Ast.tydecl) -> (mp, d)) ds
        | TModule { name; body; _ } | TFunctor { name; body; _ } -> decls_of (mp @ [ name ]) body
        | _ -> [])
      tops
  in
  let rec go mp (tops : Tast.top list) =
    List.iter
      (function
        | Tast.TType ds ->
            List.iter (fun (d : Ast.tydecl) -> Hashtbl.replace written { Ty.modpath = mp; name = d.tname.name } d) ds
        | TModule { name; sg; body; _ } ->
            go (mp @ [ name ]) body;
            seal (mp @ [ name ]) sg
        | TFunctor { name; params; sg; body; _ } ->
            let m = mp @ [ name ] in
            go m body;
            seal m sg;
            Hashtbl.replace functors m (List.map snd (decls_of [] body), sg);
            let fq = String.concat "." m in
            List.iter
              (fun (x, _, items) ->
                let pm = [ "$param"; fq; x ] in
                let names = List.filter_map (function Tast.SigType (n, _, _, _, _) -> Some n | _ -> None) items in
                List.iter
                  (function
                    | Tast.SigType (n, ar, def, s, ps) ->
                        let ids, var = param_vars ps in
                        let body =
                          match def with
                          | None -> Fixed (if s.Ast.tsendable then all_params ar else Tlocal G_sig)
                          | Some d ->
                              (* a transparent parameter type: graded by G-Data over its written
                                 definition, its parameters [ps] flowing like a declaration's *)
                              let resolve mp' n : Ty.path =
                                if mp' = [] && List.mem n names then { modpath = pm; name = n } else { modpath = mp'; name = n }
                              in
                              let named n = if List.mem n names then Some { Ty.modpath = pm; name = n } else None in
                              def_body ~params:ps ~resolve ~named ~var d
                        in
                        let params = ids in
                        fixed := { dpath = { modpath = pm; name = n }; home = pm; params; body } :: !fixed
                    | _ -> ())
                  items)
              params
        | TModuleApp { name; functor_ = fp, fname; _ } -> (
            (* N = F (Arg): F's body declarations at N's paths, sealed by F's result signature *)
            let target = fp @ [ fname ] in
            let rec find pre =
              match Hashtbl.find_opt functors (pre @ target) with
              | Some x -> Some x
              | None -> ( match List.rev pre with [] -> None | _ :: r -> find (List.rev r))
            in
            match find mp with
            | Some (ds, sg) ->
                let m = mp @ [ name ] in
                List.iter
                  (fun (d : Ast.tydecl) ->
                    let p = { Ty.modpath = m; name = d.tname.name } in
                    if not (Hashtbl.mem written p) then Hashtbl.replace written p d)
                  ds;
                seal m sg
            | None ->
                (* F not found: N's typedefs are zipped with [Mty.plain], so their
                   arrows are local (conservative), and N is not sealed, so clients see the body
                   grade of an abstract N type instead of G-Sig (true of the representation, but
                   more than the signature promises). No diagnostic is reported. *)
                ())
        | _ -> ())
      tops
  in
  go [] f.tops;
  (written, sealed, !fixed)

let user_decl ~expand written (td : Tast.typedef) : decl =
  let w = Hashtbl.find_opt written td.dpath in
  let zip wt t = match wt with Some wt -> Mty.of_written ~expand wt t | None -> Mty.plain t in
  let body =
    match (td.ddef, Option.map (fun (d : Ast.tydecl) -> d.tdef) w) with
    | `Variant cs, wd ->
        let wargs c =
          match wd with Some (Ast.Variant (wcs, _)) -> List.assoc_opt c wcs | _ -> None
        in
        Fields
          ( List.concat_map
              (fun (c, ts) ->
                match wargs c with
                | Some ws when List.length ws = List.length ts -> List.map2 (fun w t -> zip (Some w) t) ws ts
                | _ -> List.map Mty.plain ts)
              cs,
            false )
    | `Record fs, wd ->
        let wfield n =
          match wd with
          | Some (Ast.Record wfs) ->
              Option.map (fun (f : Ast.field) -> f.fty) (List.find_opt (fun (f : Ast.field) -> f.fname.name = n) wfs)
          | _ -> None
        in
        Fields (List.map (fun (n, t, _) -> zip (wfield n) t) fs, List.exists (fun (_, _, m) -> m) fs)
    | `Alias t, Some (Ast.Alias w) -> Fields ([ zip (Some w) t ], false)
    | `Alias t, _ -> Fields ([ Mty.plain t ], false)
    | `Gadt cs, wd ->
        let wargs c =
          match wd with
          | Some (Ast.Gadt gs) ->
              Option.map (fun (g : Ast.gctor) -> List.map snd g.gargs) (List.find_opt (fun (g : Ast.gctor) -> g.gname.name = c) gs)
          | _ -> None
        in
        Gfields
          (List.map
             (fun (c, vars, ts, result) ->
               let ixs =
                 match Ty.repr result with
                 | TCon (_, ixs) when List.length ixs = List.length td.dparams -> Some (List.map Mty.plain ixs)
                 | _ -> None
               in
               let ms =
                 match wargs c with
                 | Some ws when List.length ws = List.length ts -> List.map2 (fun w t -> zip (Some w) t) ws ts
                 | _ -> List.map Mty.plain ts
               in
               (* every own variable of the constructor: the recorded ones, then any other free id *)
               let named = List.map (fun (n, id) -> (id, n)) vars in
               let extra =
                 List.filter_map
                   (fun id -> if List.mem_assoc id named then None else Some (id, "_"))
                   (List.sort_uniq compare (List.concat_map ty_ids (result :: ts)))
               in
               (named @ extra, ixs, ms))
             cs)
    | `Abstract, _ -> Fixed (Tlocal G_local)
  in
  { dpath = td.dpath; home = td.dpath.modpath; params = td.dparams; body }

(* ---------- the fixpoint ---------- *)

let env (f : Tast.file) : env =
  let written, sealed, fixed = walk f in
  let imports = List.concat_map (fun (i : Tast.import) -> nli_decls ~modpath:(String.split_on_char '.' i.imodule) i.iitems) f.imports in
  (* later entries shadow earlier ones: the prelude, the imports, the functor parameters, the file *)
  let decls = Lazy.force prelude_decls @ imports @ fixed @ (let ex = Mty.expander f in List.map (fun (td : Tast.typedef) -> user_decl ~expand:(ex td.dpath.modpath) written td) f.typedefs) in
  let last = Hashtbl.create 64 in
  List.iter (fun d -> Hashtbl.replace last d.dpath d) decls;
  let decls = List.filter (fun d -> Hashtbl.find last d.dpath == d) decls in
  let all_decls = decls in
  let live = List.filter (fun d -> match d.body with Fixed _ -> false | _ -> true) decls in
  (* one least fixpoint; a GADT's constructor variables are mapped against [ix] (the live table in
     the first pass, the first pass's result frozen in the second) *)
  let solve ix =
    let table = Hashtbl.create 64 in
    List.iter (fun d -> Hashtbl.replace table d.dpath (match d.body with Fixed t -> t | Fields _ | Gfields _ -> Flows [])) all_decls;
    let env = { table; sealed } in
    let ix = match ix with Some e -> e | None -> env in
    let fields d =
      match d.body with
      | Fields (ts, mut) -> (ts, mut)
      | Gfields gs -> (List.concat_map (gadt_args (lookup ix ~inside:d.home) ~params:d.params) gs, false)
      | Fixed _ -> ([], false)
    in
    let step d =
      let old = Hashtbl.find table d.dpath in
      let ts, mut = fields d in
      let computed =
        if mut then Tlocal G_mut
        else
          let var id _ = match List.find_index (( = ) id) d.params with Some i -> F [ i ] | None -> F [] in
          let acc = List.fold_left (fun acc t -> join acc (eval env ~inside:d.home ~var t)) (F []) ts in
          match acc with L (r, _) -> Tlocal r | F is -> Flows is
      in
      let merged =
        match (old, computed) with
        | Tlocal _, _ -> old
        | Flows _, Tlocal _ -> computed
        | Flows a, Flows b -> Flows (List.sort_uniq compare (a @ b))
      in
      if merged <> old then (
        Hashtbl.replace table d.dpath merged;
        true)
      else false
    in
    let rec loop () = if List.fold_left (fun ch d -> step d || ch) false live then loop () in
    loop ();
    env
  in
  (* The first pass reads indices against the table as it grows, so an index type not yet graded
     makes a variable local (sound: a grade only grows, and a type that turns local grades its
     instances local). The second pass reads them against the first's result; it is kept when its
     own result maps every variable the same way (a self-consistent solution), else the first is. *)
  let first = solve None in
  if not (List.exists (fun d -> match d.body with Gfields _ -> true | _ -> false) live) then first
  else
    let second = solve (Some first) in
    let mapping e =
      List.concat_map
        (fun d -> match d.body with Gfields gs -> List.concat_map (gadt_args (lookup e ~inside:d.home) ~params:d.params) gs | _ -> [])
        live
    in
    if mapping second = mapping first then second else first
