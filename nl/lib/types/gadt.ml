(* GADT pattern refinement; see gadt.mli. *)

type eqs = (Ty.path * Ty.t) list

type outcome =
  | Refined of eqs
  | Impossible of Ty.t * Ty.t
  | Not_abstract of [ `Flexible of Ty.t | `Abstract_type of Ty.path | `Unknown_scrutinee ]

exception Stop of outcome

(* [repr], then while the head is a constant with an equation in [eqs], its image (a cyclic
   chain stops at the first constant seen twice). *)
let expand eqs t =
  let rec go seen t =
    match Ty.repr t with
    | Ty.TCon (p, []) as t when Ty.is_abstract p && not (List.mem p seen) -> (
        match List.assoc_opt p eqs with Some t' -> go (p :: seen) t' | None -> t)
    | t -> t
  in
  go [] t

(* Does [hit] hold of some node of [t], constants expanded through [eqs]? *)
let mentions eqs hit t =
  let rec go seen t =
    let t = Ty.repr t in
    hit t
    ||
    match t with
    | Ty.TCon (p, []) when Ty.is_abstract p && not (List.mem p seen) -> (
        match List.assoc_opt p eqs with Some t' -> go (p :: seen) t' | None -> false)
    | TVar _ -> false
    | TCon (_, args) | TTuple args -> List.exists (go seen) args
    | TArrow (_, a, b) -> go seen a || go seen b
    | TRow r -> List.exists (fun (_, p) -> match p with Some p -> go seen p | None -> false) (Ty.view_row r).tags
  in
  go [] t

let refine ~unknown ~known ~eqs ~fresh ~scrut ~result =
  let added = ref [] in
  let all () = !added @ eqs in
  let is_fresh = function Ty.TVar ({ contents = Unbound _ } as r) -> List.memq r fresh | _ -> false in
  let link r other ~s ~res =
    if mentions (all ()) (function Ty.TVar r' -> r' == r | _ -> false) other then raise (Stop (Impossible (s, res)));
    (match !r with Ty.Unbound (_, l) -> Ty.adjust ~whole:other r l other | Link _ -> ());
    r := Link other
  in
  let flexible ~scrut_side v = raise (Stop (Not_abstract (if unknown && scrut_side then `Unknown_scrutinee else `Flexible v))) in
  let equate p t ~s ~res =
    if mentions (all ()) (function Ty.TCon (q, []) -> q = p | _ -> false) t then raise (Stop (Impossible (s, res)));
    (* an image over a flexible variable would let the arm bind that variable for good *)
    let flex = ref None in
    if mentions (all ()) (function Ty.TVar _ as v when not (is_fresh v) -> flex := Some v; true | _ -> false) t then
      flexible ~scrut_side:true (Option.get !flex);
    added := !added @ [ (p, t) ]
  in
  let rec walk s r =
    let s0 = Ty.repr s and r0 = Ty.repr r in
    match (s0, r0) with
    | TVar a, TVar b when a == b -> ()
    | _, TVar b when is_fresh r0 -> link b s0 ~s:s0 ~res:r0
    | TVar a, _ when is_fresh s0 -> link a r0 ~s:s0 ~res:r0
    | _ -> (
        let s = expand (all ()) s0 and r = expand (all ()) r0 in
        let clash () = raise (Stop (Impossible (s, r))) in
        let not_abstract p = raise (Stop (Not_abstract (`Abstract_type p))) in
        match (s, r) with
        | TVar a, TVar b when a == b -> ()
        | _, TVar b when is_fresh r -> link b s0 ~s ~res:r (* an image that is a fresh cell *)
        | TVar a, _ when is_fresh s -> link a r0 ~s ~res:r
        | TVar _, _ -> flexible ~scrut_side:true s
        | _, TVar _ -> flexible ~scrut_side:false r
        | TCon (p, []), TCon (q, []) when p = q -> ()
        | TCon (p, []), _ when Ty.is_abstract p -> equate p r ~s ~res:r
        | _, TCon (q, []) when Ty.is_abstract q -> equate q s ~s ~res:r
        | TCon (p, a1), TCon (q, a2) ->
            (* an abstract constructor need not be injective: equal under the equations, or no proof *)
            if p = q && not (known p) then (if not (Ty.with_equations (all ()) (fun () -> Ty.equal s r)) then not_abstract p)
            else if p = q && List.length a1 = List.length a2 then List.iter2 walk a1 a2
            else if known p && known q then clash ()
            else not_abstract (if not (known p) then p else q)
        | TCon (p, _), (TArrow _ | TTuple _) when not (known p) -> not_abstract p
        | (TArrow _ | TTuple _), TCon (q, _) when not (known q) -> not_abstract q
        | TArrow (_, a1, b1), TArrow (_, a2, b2) -> walk a1 a2; walk b1 b2
        | TTuple t1, TTuple t2 when List.length t1 = List.length t2 -> List.iter2 walk t1 t2
        | TRow _, TRow _ -> if not (Ty.with_equations (all ()) (fun () -> Ty.equal s r)) then flexible ~scrut_side:true s
        | _ -> clash ())
  in
  match walk scrut result with () -> Refined !added | exception Stop o -> o

let skolemize cells =
  (* same-named cells of one arm get distinct names: n', n'', ... *)
  let seen = Hashtbl.create 8 in
  List.filter_map
    (fun (r, name) ->
      match !r with
      | Ty.Unbound _ ->
          let k = Option.value ~default:0 (Hashtbl.find_opt seen name) in
          Hashtbl.replace seen name (k + 1);
          let p = Ty.abstract ~arm:true (name ^ String.make k '\'') in
          r := Ty.Link (Ty.TCon (p, []));
          Some p
      | Link _ -> None)
    cells

let escapes ps t =
  let rec go t =
    match Ty.repr t with
    | Ty.TCon (p, []) when List.mem p ps -> Some p
    | TVar _ -> None
    | TCon (_, args) | TTuple args -> List.find_map go args
    | TArrow (_, a, b) -> ( match go a with Some p -> Some p | None -> go b)
    | TRow r -> List.find_map (fun (_, p) -> Option.bind p go) (Ty.view_row r).tags
  in
  go t

let known (env : Env.t) (p : Ty.path) =
  match p.modpath with
  | "$abs" :: _ -> false
  | [] when List.mem p.name Env.builtin_types -> true
  | mp -> (
      (* the scope whose own path is [mp] (a type of an enclosing module seen from inside it),
         else the module path resolved from the site, else (unqualified) any visible scope *)
      let rec own (e : Env.t) = if e.path = mp then Some e.cur else Option.bind e.outer own in
      let find (m : Env.modenv) = Hashtbl.find_opt m.types p.name in
      let decl =
        match Option.bind (own env) find with
        | Some d -> Some d
        | None -> (
            match mp with
            | [] -> List.find_map find (Env.all_scopes env)
            | _ -> Option.bind (Env.lookup_module env mp) find)
      in
      match decl with
      | Some { tdef = `Variant _ | `Record _ | `Gadt _ | `Alias _; _ } -> true
      | Some { tdef = `Abstract; _ } | None -> false)

(* The trigger scan: a constructor pattern anywhere in [e] (lambdas, letrecs, lets and
   matches included) that resolves to a GADT constructor. Cheap: one constructor lookup per
   constructor pattern, short-circuiting. *)
let gadt_matching (env : Env.t) (e : Ast.expr) =
  let rec pat (p : Ast.pat) =
    match p with
    | PWild | PVar _ | PLit _ | PRecord _ -> false
    | PCtor (qp, name, ps) ->
        (match Env.lookup_ctor env qp name with Some { cgadt = Some _; _ } -> true | _ -> false) || List.exists pat ps
    | PList ps | PTuple ps | POr ps -> List.exists pat ps
    | PCons (a, b) -> pat a || pat b
    | PAs (q, _) | PAnnot (q, _) -> pat q
  in
  let rec go (e : Ast.expr) =
    match e.e with
    | ELit _ | EVar _ | ETodo _ | EUnreachable | EAssert _ | EAssume _ -> false
    | ECtor (_, _, xs) | EList xs | ETuple xs | EDo xs -> List.exists go xs
    | EApp (f, xs) -> go f || List.exists go xs
    | ERecord fs -> List.exists (fun (_, x) -> go x) fs
    | EUpdate (x, fs) -> go x || List.exists (fun (_, y) -> go y) fs
    | EField (x, _) | ELabel (_, x) | EAnnot (x, _) | EDeref x | ERef x | EUnsafeSendable (x, _) -> go x
    | ELambda (_, _, b) -> go b
    | ELet (bs, b) | ELetQ (bs, b) -> List.exists (fun (p, x) -> pat p || go x) bs || go b
    | ELetrec (fs, b) -> List.exists (fun (_, _, _, x) -> go x) fs || go b
    | EIf (a, b, c) -> go a || go b || go c
    | EMatch (s, cls) ->
        go s || List.exists (fun (c : Ast.clause) -> pat c.cpat || Option.fold ~none:false ~some:go c.guard || go c.body) cls
    | ESet (a, b) -> go a || go b
    | EParallel (p, bs, b) -> go p || List.exists (fun (_, x) -> go x) bs || go b
  in
  go e

let possible env ~eqs (ci : Env.ctor_info) ty =
  let cells = List.map (fun _ -> ref (Ty.Unbound (Ty.fresh_id (), max_int))) ci.cparams in
  let m = List.map2 (fun id r -> (id, Ty.TVar r)) ci.cparams cells in
  let res = Ty.subst m ci.cresult and args = List.map (Ty.subst m) ci.cargs in
  let names =
    match ci.cgadt with Some ns when List.length ns = List.length cells -> ns | _ -> List.map (fun _ -> "t") cells
  in
  let leftovers () = ignore (skolemize (List.combine cells names)) in
  match refine ~unknown:false ~known:(known env) ~eqs ~fresh:cells ~scrut:ty ~result:res with
  | Impossible _ -> None
  | Refined added -> leftovers (); Some (args, eqs @ added)
  | Not_abstract _ -> leftovers (); Some (args, eqs)
