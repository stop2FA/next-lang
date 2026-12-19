(* Top-level checking (03 §2-§5): type declarations, fn signatures and groups, vals, tests and
   properties, opens and imports, in the order of [Order.plan]; the end-of-definition row pass
   ([finalize]) and the per-definition row diagnostics. Expressions and patterns are typed by
   [Infer]; modules, functors and signatures by [Modules], reached through [module_hook]. *)

open Ast
open Infer

(* a label in scope shadowed by a later field declaration or by a later (open ..)
   (either order); resolution stays last-wins, so this is a warning naming both fields *)
let label_shadowed ?(decl = false) ctx env ~loc ~path ~by ?opened name =
  match Env.lookup_field_in env [] name with
  | None -> ()
  | Some (g : Env.field_info) ->
      let rec_of (fi : Env.field_info) = match Ty.repr fi.frecord with TCon (p, _) -> Some p | _ -> None in
      let rec is_prefix a b = match (a, b) with [], _ -> true | x :: a, y :: b -> x = y && is_prefix a b | _ -> false in
      (* a declaration in a nested module shadows the enclosing modules' labels by lexical scope, as any
         name does: only a label an open brought in counts there *)
      let enclosing = decl && match rec_of g with Some p -> is_prefix p.modpath (Env.module_path env) | None -> false in
      let same = enclosing || match opened with Some o -> rec_of o = rec_of g | None -> false in
      if not same then
        let old = match rec_of g with Some p -> Ty.path_to_string p | None -> g.ftype_name in
        report ctx
          (Diag.make ~code:"type/label-shadowed" ~span:loc ~path
             ~fixes:[ hint (Printf.sprintf "write the other record's label qualified (M.%s), or rename one of the fields" name) ]
             (Printf.sprintf "%s shadows `%s`'s field `%s`: an unqualified `%s` now selects the later one" by old name name))

let type_decls ctx (top : Ast.top) (ds : Ast.tydecl list) =
  let env = ctx.env in
  let cur = Env.current_modenv env in
  let loc = top.loc and path = top.path in
  let dup kind n =
    report ctx
      (Diag.make ~code:"parse/duplicate-binder" ~span:loc ~path
         ~fixes:[ hint (Printf.sprintf "rename one of the %ss %s" kind n) ]
         (Printf.sprintf "%s %s is declared twice in this module" kind n))
  in
  let infos =
    List.map
      (fun (d : Ast.tydecl) ->
        let ids = List.map (fun _ -> Ty.fresh_id ()) d.tparams in
        let vars = List.map (fun id -> Ty.TVar (ref (Ty.Unbound (id, 1)))) ids in
        let tpath = { Ty.modpath = Env.module_path env; name = d.tname.name } in
        if Hashtbl.mem cur.types d.tname.name then dup "type" d.tname.name;
        (* the placeholder is `Gadt for a GADT, so a refined index written anywhere in the group (a
           self-use, another member in either order, a variant, record or alias body) is reported by
           [resolve_in]; [apply_decl] reads only `Alias, so the placeholder resolves as `Abstract does *)
        let placeholder =
          match d.tdef with Gadt gs -> `Gadt (List.map (fun (g : Ast.gctor) -> g.gname.name) gs) | _ -> `Abstract
        in
        Env.add_type env d.tname.name { tshim = None; tpath; tparams = ids; tdef = placeholder; tphantom = []; tonce = d.tonce; ttarget = None };
        if d.tonce then ctx.st.once_types <- tpath :: ctx.st.once_types;
        Hashtbl.replace ctx.st.type_sites (Ty.path_to_string tpath) (loc, path);
        (d, ids, vars, tpath))
      ds
  in
  List.iter
    (fun ((d : Ast.tydecl), ids, vars, tpath) ->
      let tbl = ref (List.combine d.tparams vars) in
      let conv t = resolve_in ctx tbl ~mode:`Decl ~loc ~path t in
      let cresult = Ty.TCon (tpath, vars) in
      let recorded = ref `Abstract in
      let tdef =
        match d.tdef with
        | Variant (cs, inl) ->
            let tags = List.map fst cs in
            let vs = ref [] in
            List.iteri
              (fun i (c, args) ->
                if Hashtbl.mem cur.ctors c then dup "constructor" c
                else
                  let cargs = List.map conv args in
                  let cfields = Option.map (List.map (fun (f : Ast.field) -> f.fname.name)) (List.assoc_opt c inl) in
                  vs := (c, cargs) :: !vs;
                  Env.add_ctor env c
                    { cty = d.tname.name; cargs; cparams = ids; cresult; tag_index = i; all_tags = tags; cgadt = None; cprivate = None; cfields })
              cs;
            recorded := `Variant (List.rev !vs);
            `Variant tags
        | Record fs ->
            let names = List.map (fun (f : Ast.field) -> f.fname.name) fs in
            let rs = ref [] in
            List.iter
              (fun (f : Ast.field) ->
                if Hashtbl.mem cur.fields f.fname.name then dup "field" f.fname.name
                else
                  let () = label_shadowed ~decl:true ctx env ~loc:f.fname.loc ~path:f.fname.ipath ~by:(Printf.sprintf "field `%s` of `%s`" f.fname.name d.tname.name) f.fname.name in
                  let fty = conv f.fty in
                  rs := (f.fname.name, fty, f.fmutable) :: !rs;
                  Env.add_field env f.fname.name
                    { ftype_name = d.tname.name; fty; fparams = ids; frecord = cresult;
                      fmutable = f.fmutable; all_fields = names; fprivate = None })
              fs;
            recorded := `Record (List.rev !rs);
            `Record names
        | Alias t ->
            let t = conv t in
            recorded := `Alias t;
            `Alias t
        | Gadt gs ->
            let name = d.tname.name in
            let tags = List.map (fun (g : Ast.gctor) -> g.gname.name) gs in
            let k = List.length d.tparams in
            let shape = if k = 0 then name else "(" ^ String.concat " " (name :: List.init k (fun _ -> "_")) ^ ")" in
            let ok = ref [] in
            List.iteri
              (fun i (g : Ast.gctor) ->
                let c = g.gname.name in
                let gdiag code fix msg = report ctx (Diag.make ~code ~span:g.gloc ~path:g.gpath ~fixes:[ fix ] msg) in
                let rtext = Ast.ty_text g.gresult in
                (* (1) the result's head is the type being declared, one index per head parameter *)
                let head =
                  match g.gresult with
                  | TName (p, h, args) -> Some (p = [] && h = name, qual p h, args, g.gpath @ [ 2; 0 ])
                  | TVar h -> Some (h = name, h, [], g.gpath @ [ 2 ])
                  | _ -> None
                in
                let head_ok =
                  match head with
                  | Some (true, _, args, _) when List.length args = k -> Some args
                  | Some (true, _, args, _) ->
                      let n = List.length args in
                      gdiag "type/gadt-result-head"
                        (hint (Printf.sprintf "give `%s` exactly %d %s" name k (if k = 1 then "index" else "indices")))
                        (Printf.sprintf "%s has %d %s; `%s` takes %d" rtext n (if n = 1 then "index" else "indices") name k);
                      None
                  | (Some (false, _, _, _) | None) as h ->
                      let fix =
                        match h with
                        | Some (_, written, args, hpath) when List.length args = k ->
                            replace_fix ctx ~applicability:Machine ~path:hpath
                              (Printf.sprintf "replace %s with %s" written name) name
                        | _ -> hint (Printf.sprintf "make the result type %s" shape)
                      in
                      gdiag "type/gadt-result-head" fix
                        (Printf.sprintf "constructor `%s` must build %s; its result type is %s" c shape rtext);
                      None
                in
                match head_ok with
                | None -> ()
                | Some written -> (
                    (* (2) no refinement in an index *)
                    match List.find_map first_refine written with
                    | Some r -> refined_index ctx ~loc:g.gloc ~path:g.gpath name r
                    | None -> (
                        (* the constructor's own variables: the head's names, then any single letter *)
                        let tbl = ref (List.map (fun p -> (p, Ty.fresh_var 1)) d.tparams) in
                        let res t = resolve_in ctx tbl ~mode:`Gctor ~loc:g.gloc ~path:g.gpath t in
                        let before = !(ctx.diags) in
                        let cargs = List.map (fun (_, t) -> res t) g.gargs in
                        let gres = res g.gresult in
                        let rec since l = if l == before then [] else match l with d :: r -> d :: since r | [] -> [] in
                        let refined_arg =
                          List.exists (fun (d : Diag.t) -> d.code = "type/gadt-refined-index") (since !(ctx.diags))
                        in
                        let rec cells acc t =
                          match Ty.repr t with
                          | Ty.TVar r -> if is_sentinel_cell ctx r || List.memq r acc then acc else acc @ [ r ]
                          | TCon (_, a) | TTuple a -> List.fold_left cells acc a
                          | TArrow (_, a, b) -> cells (cells acc a) b
                          | TRow r ->
                              List.fold_left (fun acc (_, p) -> match p with Some p -> cells acc p | None -> acc) acc
                                (Ty.view_row r).tags
                        in
                        let rcells = cells [] gres in
                        (* (3) every argument variable occurs in the result *)
                        (* a refined index in an argument was reported by [resolve_in]: one diagnostic per gctor *)
                        if refined_arg then ()
                        else
                        match List.find_opt (fun r -> not (List.memq r rcells)) (List.fold_left cells [] cargs) with
                        | Some r ->
                            let v =
                              match List.find_opt (fun (_, t) -> match Ty.repr t with Ty.TVar r' -> r' == r | _ -> false) !tbl with
                              | Some (n, _) -> n
                              | None -> Ty.to_string (Ty.TVar r)
                            in
                            gdiag "type/gadt-existential"
                              (hint (Printf.sprintf "add `%s` to the result type's indices, or give the argument a concrete type" v))
                              (Printf.sprintf "constructor `%s` of `%s`: type variable `%s` of an argument is not in its result type %s" c
                                 name v rtext)
                        | None ->
                            if Hashtbl.mem cur.ctors c then dup "constructor" c
                            else
                              let cparams =
                                List.filter_map (fun r -> match !r with Ty.Unbound (id, _) -> Some id | Ty.Link _ -> None) rcells
                              in
                              let names =
                                List.filter_map
                                  (fun r ->
                                    match !r with
                                    | Ty.Link _ -> None
                                    | Ty.Unbound _ -> (
                                        match List.find_opt (fun (_, t) -> match Ty.repr t with Ty.TVar r' -> r' == r | _ -> false) !tbl with
                                        | Some (n, _) -> Some n
                                        | None -> Some (Ty.to_string (Ty.TVar r))))
                                  rcells
                              in
                              (* every variable written in the constructor, before alias expansion:
                                 one written only under a phantom alias ([(ph b)] = int) is still
                                 the constructor's own and Emit must quote it *)
                              let written_vars =
                                let acc = ref [] in
                                let rec go (t : Ast.ty) =
                                  match t with
                                  | Ast.TVar n -> if not (List.mem n !acc) then acc := !acc @ [ n ]
                                  | TName (_, _, a) | TTuple a -> List.iter go a
                                  | TArrow (a, r) -> List.iter (fun (_, x) -> go x) a; go r
                                  | TRefine (_, t, _) | TSendable t -> go t
                                  | TResult (t, RowType e) -> go t; go e
                                  | TResult (t, Row tags) -> go t; List.iter (fun (_, ts) -> List.iter go ts) tags
                                in
                                go g.gresult;
                                List.iter (fun (_, t) -> go t) g.gargs;
                                List.filter_map
                                  (fun n ->
                                    if List.mem n names then None
                                    else
                                      match Option.map Ty.repr (List.assoc_opt n !tbl) with
                                      | Some (Ty.TVar { contents = Unbound (id, _) }) -> Some (n, id)
                                      | _ -> None)
                                  !acc
                              in
                              ok := (c, List.combine names cparams @ written_vars, cargs, gres) :: !ok;
                              Env.add_ctor env c
                                { cty = name; cargs; cparams; cresult = gres; tag_index = i; all_tags = tags; cgadt = Some names; cprivate = None; cfields = None })))
              gs;
            recorded := `Gadt (List.rev !ok);
            `Gadt tags
      in
      ctx.st.typedefs <- { Tast.dpath = tpath; dparams = ids; ddef = !recorded } :: ctx.st.typedefs;
      Hashtbl.replace cur.types d.tname.name { tshim = None; tpath; tparams = ids; tdef; tphantom = []; tonce = d.tonce; ttarget = None })
    infos;
  (* a non-once type holding a once type, and a mutable field holding one, are
     once/in-container at the declaration (a once type nested in an argument is refused where it is
     written, by [resolve_in]). Decided on the resolved types, aliases expanded: an
     alias is no holder (it is what it names), and [once] on one is type/once-mismatch unless what
     it names is once. *)
  if once_on ctx then
    List.iter
      (fun ((d : Ast.tydecl), _, _, tpath) ->
        let once t = ty_once ctx (ref []) t in
        let at_top = (loc, path) in
        let field_site n =
          match d.tdef with
          | Record fs -> (
              match List.find_opt (fun (f : Ast.field) -> f.fname.name = n) fs with Some f -> (f.fname.loc, f.fname.ipath) | None -> at_top)
          | _ -> at_top
        in
        let gctor_site c =
          match d.tdef with
          | Gadt gs -> ( match List.find_opt (fun (g : Ast.gctor) -> g.gname.name = c) gs with Some g -> (g.gloc, g.gpath) | None -> at_top)
          | _ -> at_top
        in
        let holds (span, p) t = if not d.tonce then report ctx (Nli.holds_once_diag ~span ~path:p d.tname.name (Ty.to_string t)) in
        match List.find_opt (fun (td : Tast.typedef) -> td.dpath = tpath) ctx.st.typedefs with
        | None -> ()
        | Some td -> (
            match td.ddef with
            | `Variant cs -> List.iter (fun (_, ts) -> List.iter (fun t -> if once t then holds at_top t) ts) cs
            | `Record fs ->
                List.iter
                  (fun (f, t, mut) ->
                    if once t then
                      let span, p = field_site f in
                      if mut then report ctx (Nli.mutable_once_diag ~span ~path:p f (Ty.to_string t)) else holds (span, p) t)
                  fs
            | `Gadt gs -> List.iter (fun (c, _, ts, _) -> List.iter (fun t -> if once t then holds (gctor_site c) t) ts) gs
            | `Alias t ->
                if d.tonce && (not (once t)) && ty_container ctx (ref []) t = None then
                  report ctx (Nli.alias_once_diag ~span:loc ~path d.tname.name (match d.tdef with Alias w -> Ast.ty_text w | _ -> Ty.to_string t))
            | `Abstract -> ()))
      infos

type fnsig = { fparams : (ident * Ty.t) list; fret : Ty.t; ftbl : (string * Ty.t) list; fscheme : Ty.scheme }

(* [Ty.generalize] canonicalises rows and raises on a tag with two payloads: reported as
   error/row-payload-mismatch at the definition, with a monomorphic scheme. *)
let generalize_at ctx ~loc ~path level t =
  try Ty.generalize level t
  with Ty.Row_payload_mismatch (n, x, y) ->
    report ctx (mismatch_diag ctx ~loc ~path ~expected:x ~actual:y (UPayload (n, x, y)));
    { Ty.vars = []; rvars = []; body = t }

let fn_signature ctx (top : Ast.top) (name : ident) params ret =
  let tbl = ref [] in
  let res t = resolve_in ctx tbl ~mode:`Quant ~loc:top.loc ~path:top.path t in
  (* an (affine a) fn's [a] is once in its written types *)
  let ab = match top.t with Fn { attrs; _ } -> List.filter_map (function Ast.Affine ns -> Some (Nli.Affine ns) | Ast.Borrow ns -> Some (Nli.Borrow ns) | _ -> None) attrs | _ -> [] in
  let saved = ctx.st.affine_names in
  ctx.st.affine_names <- List.concat_map (function Nli.Affine ns -> ns | _ -> []) ab;
  let fparams, fret =
    Fun.protect ~finally:(fun () -> ctx.st.affine_names <- saved) (fun () ->
        let fparams = List.map (fun (id, t) -> (id, res t)) params in
        (fparams, res ret))
  in
  (* a labelled parameter [(~x : T)] is a labelled arrow component *)
  let lbls =
    match top.t with
    | Fn { labels; _ } ->
        if List.length labels <> List.length fparams then invalid_arg "fn_signature: labels and parameters differ in length";
        List.map ty_lbl labels
    | _ -> List.map (fun _ -> Ty.Nolabel) fparams
  in
  let fscheme = generalize_at ctx ~loc:top.loc ~path:top.path ctx.level (Ty.larrows (List.combine lbls (List.map snd fparams)) fret) in
  let attrs = (match top.t with Fn { attrs; _ } when List.mem Ast.Lemma attrs -> [ Nli.Lemma ] | _ -> []) @ ab in
  (* a fn carrying (affine ..) or (borrow ..) keeps its written arrow, so a
     call site maps the affine names to the scheme's variables ([Env.written_vars]) *)
  let wty =
    match top.t with
    | Fn { labels; params = ps; ret = r; _ } when ab <> [] ->
        Some
          (Ast.TArrow
             ( List.map2
                 (fun ((id : ident), t) l -> ((match Core_parse.plabel_text l with Some x -> Some x | None -> Some id.name), t))
                 ps labels,
               r ))
    | _ -> None
  in
  Env.add_value ctx.env name.name { scheme = fscheme; ml_name = name.name; attrs; wty; origin = `User top.loc; vpath = Env.module_path ctx.env @ [ name.name ] };
  Hashtbl.replace ctx.st.fn_pnames (Env.module_path ctx.env @ [ name.name ]) (List.map (fun ((id : ident), _) -> id.name) fparams);
  { fparams; fret; ftbl = List.rev !tbl; fscheme }

(* After checking a body against an annotation: every annotation variable must still be a distinct
   unbound variable. *)
let rigid ctx ~loc ~path who tbl =
  let seen = ref [] in
  List.iter
    (fun (n, v) ->
      match Ty.repr v with
      | Ty.TVar r when not (List.memq r !seen) -> seen := r :: !seen
      | t ->
          if not (has_sentinel ctx t) then
            report ctx
              (Diag.make ~code:"type/mismatch" ~span:loc ~path ~expected:n ~actual:(Ty.to_string t) ~env:(env_excerpt ctx)
                 ~fixes:[ hint (Printf.sprintf "replace %s with %s in the annotation of %s" n (Ty.to_string t) who) ]
                 (Printf.sprintf "the annotation of %s makes %s polymorphic, but the body needs %s = %s" who n n
                    (Ty.to_string t))))
    tbl

let rec unbound_vars ctx t =
  match Ty.repr t with
  | Ty.TVar r -> if is_sentinel_cell ctx r then [] else [ t ]
  | TCon (_, a) | TTuple a -> List.concat_map (unbound_vars ctx) a
  | TArrow (_, a, b) -> unbound_vars ctx a @ unbound_vars ctx b
  | TRow r -> List.concat_map (fun (_, p) -> match p with Some p -> unbound_vars ctx p | None -> []) (Ty.view_row r).tags

(* ---------- rows at the end of a top-level definition ---------- *)

(* Bind every row variable still open in [t] to the empty closed row: after a top-level
   definition is checked its rows are final (11 §1.2: open rows never reach emission). The
   definition's own type is closed by its annotation, so only local rows are affected. *)
let rec close_rows t =
  match Ty.repr t with
  | Ty.TVar _ -> ()
  | TCon (_, a) | TTuple a -> List.iter close_rows a
  | TArrow (_, a, b) -> close_rows a; close_rows b
  | TRow r -> (
      let v = Ty.view_row r in
      List.iter (fun (_, p) -> Option.iter close_rows p) v.tags;
      match v.rest with
      | RVar ({ contents = RUnbound _ } as rv) -> rv := RLink { tags = []; rest = Closed }
      | _ -> ())

let snapshot r = let v = resolved_row r in { Ty.tags = v.tags; rest = Ty.Closed }

(* Coercion from the error row of [ty] to [sup]: [None] when the rows are equal (11 §1.2). *)
let coercion_target ty sup =
  match err_row ty with
  | Some sub when tag_names sub = tag_names sup -> None
  | Some _ -> Some (snapshot sup)
  | None -> None

(* Close the definition's rows, then decide every tentative coercion: a [let?] operand keeps
   its target only when its row is strictly narrower than the let?'s; a [Coerce] whose operand's
   row turned out equal is dropped. Rows in [Coerce]/[LetQ] are snapshots of the final closed
   rows, but they still contain payload type cells: the emitter must [Ty.repr_row] (or
   [view_row]) every [Coerce]/[LetQ] row it prints. *)
let close_expr (e : Tast.expr) =
  iter_expr
    (fun (x : Tast.expr) ->
      close_rows x.ty;
      match x.e with Lambda (ps, _) -> List.iter (fun (_, t) -> close_rows t) ps
      | Letrec (fs, _) -> List.iter (fun (_, ps, _, _) -> List.iter (fun (_, t) -> close_rows t) ps) fs
      | _ -> ())
    e

(* The exhaustiveness checks deferred on open rows, in source order. *)
let run_pending ctx =
  let ps = List.rev ctx.st.pending in
  ctx.st.pending <- [];
  List.iter (fun f -> f ()) ps

(* Row subtraction for a catch-all [(Error x)] typed while its scrutinee row was open: once the
   row is closed, the tags not fully handled by earlier unguarded arms (as on a closed row). *)
let late_remaining (s : Tast.expr) (cls : Tast.clause list) =
  match result_row s.ty with
  | Some (_, r) when row_closed r ->
      let r = resolved_row r in
      let _, cls =
        List.fold_left_map
          (fun handled (c : Tast.clause) ->
            let c =
              match (c.pat, c.remaining_row) with
              | PCtor ("Error", [ PVar _ ], false, _, _), None -> { c with remaining_row = Some (Exhaust.remaining_tags r ~handled) }
              | _ -> c
            in
            let handled =
              if c.guard = None then match Exhaust.handled_tag c.pat with Some t -> t :: handled | None -> handled
              else handled
            in
            (handled, c))
          [] cls
      in
      cls
  | _ -> cls

(* [relink old new]: each rebuilt node, so tables keyed by node identity ([Tast.file.let_gen]) follow it *)
let fin_expr ?(relink = fun _ _ -> ()) (e : Tast.expr) : Tast.expr =
  let rec fin (e : Tast.expr) : Tast.expr =
    let d : Tast.expr_desc =
      match e.e with
      | (Lit _ | Var _ | Todo _ | Unreachable | Omit) as d -> d
      | Ctor c -> Ctor { c with args = List.map fin c.args }
      | App (x, xs) -> App (fin x, List.map fin xs)
      | List xs -> List (List.map fin xs)
      | Tuple xs -> Tuple (List.map fin xs)
      | Do xs -> Do (List.map fin xs)
      | Record (fs, p) -> Record (List.map (fun (n, x) -> (n, fin x)) fs, p)
      | Update (x, fs, p) -> Update (fin x, List.map (fun (n, y) -> (n, fin y)) fs, p)
      | Field (x, n, m, _fp) -> Field (fin x, n, m, _fp)
      | Deref x -> Deref (fin x)
      | Ref x -> Ref (fin x)
      | RuntimeCheck (l, p, k) -> RuntimeCheck (l, fin p, fin k)
      | Assert (x, s) -> Assert (fin x, s)
      | Assume x -> Assume (fin x)
      | Lambda (ps, b) -> Lambda (ps, fin b)
      | Let (bs, b) -> Let (List.map (fun (p, x) -> (p, fin x)) bs, fin b)
      | LetQ { binds; body; row } ->
          let binds =
            List.map
              (fun (p, x, tgt) ->
                let x = fin x in
                (p, x, Option.bind tgt (coercion_target x.ty)))
              binds
          in
          LetQ { binds; body = fin body; row = snapshot row }
      | Letrec (fs, b) -> Letrec (List.map (fun (n, ps, ls, x) -> (n, ps, ls, fin x)) fs, fin b)
      | If (a, b, c) -> If (fin a, fin b, fin c)
      | Match (s, cls) ->
          Match
            ( fin s,
              List.map
                (fun (c : Tast.clause) -> { c with guard = Option.map fin c.guard; body = fin c.body })
                (late_remaining s cls) )
      | Coerce (x, r) -> (
          let x = fin x in
          match coercion_target x.ty r with Some r -> Coerce (x, r) | None -> x.e)
      | Set (a, b) -> Set (fin a, fin b)
      | Div (a, b) -> Div (fin a, fin b)
      | Rem (a, b) -> Rem (fin a, fin b)
      | SetField (a, f, b, _fp) -> SetField (fin a, f, fin b, _fp)
      | Parallel { pool; binds; body } ->
          Parallel { pool = fin pool; binds = List.map (fun (n, x) -> (n, fin x)) binds; body = fin body }
      | Unsafe (x, r) -> Unsafe (fin x, r)
    in
    let e' = { e with e = d } in
    relink e e';
    e'
  in
  fin e

(* Close the rows of every expression of one top-level definition, run the exhaustiveness
   checks deferred on its open rows, then decide its coercions. *)
let finalize_all ctx (es : Tast.expr list) : Tast.expr list =
  List.iter close_expr es;
  run_pending ctx;
  let keys = Hashtbl.create 16 in
  List.iter (fun ((x : Tast.expr), _) -> Hashtbl.replace keys (x.loc, x.path) ()) ctx.st.let_gen;
  let relink (old : Tast.expr) (e : Tast.expr) =
    if Hashtbl.mem keys (old.loc, old.path) then
      ctx.st.let_gen <- List.map (fun ((x : Tast.expr), ids) -> if x == old then (e, ids) else (x, ids)) ctx.st.let_gen
  in
  List.map (fin_expr ~relink) es

let finalize ctx e = match finalize_all ctx [ e ] with [ e ] -> e | _ -> assert false

(* The closed row of a top-level annotation's result type, for error/row-open-in-sig and
   error/unused-tag; [path] is the annotation's node. *)
let sig_rows_of ~kind ~who ~path (ast : Ast.ty) (t : Ty.t) =
  match (ast, result_row t) with
  | TResult (_, Row _), Some (_, r) when row_closed r ->
      [ { names = tag_names r; srow = r; spath = path @ [ 2 ]; who; kind; extra = []; first = None } ]
  | _ -> []

let rec has_string_row t =
  match Ty.repr t with
  | Ty.TCon (p, [ a; e ]) when is_result_path p -> Ty.equal e Ty.string_ || has_string_row a || has_string_row e
  | TCon (_, a) | TTuple a -> List.exists has_string_row a
  | TArrow (_, a, b) -> has_string_row a || has_string_row b
  | TVar _ | TRow _ -> false

let string_row ctx ~loc ~path who tys =
  if ctx.strict && List.exists has_string_row tys then
    report ctx
      (Diag.make ~code:"error/string-row" ~span:loc ~path
         ~fixes:[ hint "declare an error row such as (| (Failed string)) instead of string" ]
         (Printf.sprintf "%s uses (result T string); prefer a typed error row" who))

(* error/unused-tag: the declared row lists tags the body can never produce. *)
let unused_tags ctx ~loc s =
  let unused = List.filter (fun n -> not (List.mem n ctx.st.produced)) s.names in
  if unused <> [] then (
    let kept = List.filter (fun (n, _) -> not (List.mem n unused)) (resolved_row s.srow).tags in
    let row = Ty.to_string (closed_row kept) in
    report ctx
      (Diag.make ~code:"error/unused-tag" ~span:loc ~path:s.spath
         ~fixes:[ replace_fix ctx ~applicability:Maybe ~path:s.spath ("declare the row " ^ row) row ]
         (Printf.sprintf "%s %s declares error tag%s %s, which its body never produces" s.kind s.who
            (if List.length unused = 1 then "" else "s")
            (String.concat ", " unused))))

(* Names an item declares, keyed by namespace (see [state.later]). *)
let declared_names (t : Ast.top) =
  match t.t with
  | Fn { name; _ } | Val { name; _ } | Measure { name; _ } -> [ "v:" ^ name.name ]
  | Type ds ->
      List.concat_map
        (fun (d : Ast.tydecl) ->
          ("t:" ^ d.tname.name)
          :: (match d.tdef with
             | Variant (cs, _) -> List.map (fun (c, _) -> "c:" ^ c) cs
             | Record fs -> List.map (fun (f : Ast.field) -> "f:" ^ f.fname.name) fs
             | Gadt gs -> List.map (fun (g : Ast.gctor) -> "c:" ^ g.gname.name) gs
             | Alias _ -> []))
        ds
  | Module { name; _ } | ModuleApp { name; _ } | Functor { name; _ } -> [ "m:" ^ name.name ]
  | _ -> []

(* an (example ..)'s test name: the file's module, not the path given on the command line *)
let example_name m (loc : Loc.span) = Printf.sprintf "example %s:%d:%d" m loc.start.line loc.start.col

let use_example_name ctx (t : top) =
  let base = example_name ctx.st.module_name (ctx.st.example_site t.path t.loc) in
  let k = 1 + Option.value (Hashtbl.find_opt ctx.st.example_uses base) ~default:0 in
  Hashtbl.replace ctx.st.example_uses base k;
  if k = 1 then base else Printf.sprintf "%s.%d" base k

let claim_test_name ctx (t : top) n =
  if Hashtbl.mem ctx.st.test_names n then
    report ctx
      (Diag.make ~code:"parse/bad-form" ~span:(ctx.st.example_site t.path t.loc) ~path:t.path
         ~fixes:[ { Diag.title = "give the test a name no other test, property or example of the file has"; applicability = Hint; kind = None; cls = Local; edits = [] } ]
         ("duplicate test name: " ^ n))
  else Hashtbl.replace ctx.st.test_names n ()

let anchor_name (t : Ast.top) =
  match t.t with
  | Fn { name; _ } | Val { name; _ } | Measure { name; _ } | Pred { name; _ } | Qualifier { name; _ } | Module { name; _ } | ModuleApp { name; _ } | Functor { name; _ } | Sig { name; _ } ->
      name.name
  | Type (d :: _) -> d.tname.name
  | Test (n, _) | TestIo (n, _) | Property (n, _, _) -> Printf.sprintf "test \"%s\"" n
  | Example _ -> "example"
  | _ -> "this item"

(* Modules, functors and named signatures are checked by [Modules] (which calls back into
   [infer_tops]); it installs itself here when linked. *)
let module_hook : (ctx -> Ast.top -> Tast.top option) ref = ref (fun _ _ -> invalid_arg "Modules not linked")

(* called with the environment a module item is checked in, before it is checked; the
   driver sets it to judge the items a (sql-queries ..) form expands to (Sql_build_shadow) *)
let gen_hook : (Env.t -> Ast.top -> unit) ref = ref (fun _ _ -> ())

(* Items are checked in the order of [Order.plan]: source order, fn SCCs at their first member
   (callees first). Non-fn names are registered only when their item is reached, so a forward
   reference to them fails and is reported as "declared later" ([state.later]). *)
(* Paths of the nodes whose value is the value of [e]: [e] itself, then through if branches,
   match arms, let bodies and the last expression of a do. *)
let rec tail_paths (e : Ast.expr) =
  e.path
  :: (match e.e with
     | EIf (_, a, b) -> tail_paths a @ tail_paths b
     | EMatch (_, cls) -> List.concat_map (fun (c : Ast.clause) -> tail_paths c.body) cls
     | ELet (_, b) | ELetQ (_, b) | ELetrec (_, b) -> tail_paths b
     | EDo (_ :: _ as xs) -> tail_paths (List.nth xs (List.length xs - 1))
     | _ -> [])

(* An import at [path] may share intermediate modules with earlier imports but never replace anything:
   [Some msg] when a module on the path was defined in this file, or the path itself already holds
   an earlier import's module. *)
let import_overlap (ctx : ctx) path =
  let dotted = String.concat "." in
  let owned p = List.find_opt (fun (i : Tast.import) -> i.imodule = dotted p || String.starts_with ~prefix:(dotted p ^ ".") i.imodule) ctx.st.imports in
  let rec go (m : Env.modenv) prefix = function
    | [] -> None
    | s :: rest -> (
        let p = prefix @ [ s ] in
        match Hashtbl.find_opt m.modules s with
        | None -> None
        | Some sub -> (
            match owned p with
            | None -> Some (Printf.sprintf "module `%s` is defined in this file; import it under another name" (dotted p))
            | Some i when rest = [] ->
                Some (Printf.sprintf "module `%s` already holds the import `%s`; import `%s` first or under another name" (dotted p) i.imodule (dotted p))
            | Some i when i.imodule = dotted p ->
                Some (Printf.sprintf "module `%s` is itself an import and cannot also hold `%s`; import one of them under another name" (dotted p) (dotted path))
            | Some _ -> go sub p rest))
  in
  go ctx.env.cur [] path

(* A type/mismatch reported since [before] at a tail position of a fn body, against the declared
   return type, points at that annotation (10 §6). *)
let return_site ctx ~before ~(body : Ast.expr) ~ret ~loc ~path =
  let rets = Ty.to_string ret and tails = tail_paths body in
  let rec go l =
    if l == before then l
    else
      match l with
      | (d : Diag.t) :: rest ->
          let d =
            if d.code = "type/mismatch" && d.expected = Some rets && d.secondary = [] && List.mem d.primary.path tails then
              { d with secondary = [ (Diag.info loc path, Printf.sprintf "return type %s declared here" rets) ] }
            else d
          in
          d :: go rest
      | [] -> []
  in
  ctx.diags := go !(ctx.diags)

(* A pred, qualifier or invariant: its binders typed from their annotations, its body checked [bool]
   in their scope (06 §2.4, §7.5). The body is logic: nothing is emitted for it. *)
let logic_top ctx (t : Ast.top) (params : (ident * Ast.ty) list) (body : Ast.expr) =
  let tbl = ref [] in
  let ps = List.map (fun (id, ty) -> (id, resolve_in ctx tbl ~mode:`Quant ~loc:t.loc ~path:t.path ty)) params in
  let env = List.fold_left (fun e (id, ty) -> Env.bind_local e id ty) ctx.env ps in
  let saved = ctx.st.in_pred in
  ctx.st.in_pred <- true;
  let tb = Fun.protect ~finally:(fun () -> ctx.st.in_pred <- saved) (fun () -> check_expr { ctx with env; level = ctx.level + 1 } body Ty.bool_) in
  flush_comparisons ctx;
  (List.map (fun ((id : ident), ty) -> (local_ml id, ty)) ps, finalize ctx tb)

let infer_tops ctx (tops : Ast.top list) : Tast.top list =
  let later = Hashtbl.create 16 in
  List.iter (fun t -> List.iter (fun k -> Hashtbl.replace later k (anchor_name t)) (declared_names t)) tops;
  let saved_later = ctx.st.later in
  ctx.st.later <- later :: saved_later;
  let declare t = List.iter (Hashtbl.remove later) (declared_names t) in
  (* every pred of this scope is known before any top is checked: a pred body or a contract may name one declared later (a cycle is refine/bad-pred) *)
  let mp0 = Env.module_path ctx.env in
  List.iter
    (fun (t : Ast.top) ->
      match t.t with
      | Pred { name; params; _ } ->
          ctx.st.preds <- (mp0, name.name, Ty.arrows (List.map (fun _ -> Ty.fresh_var (ctx.level + 1)) params) Ty.bool_) :: ctx.st.preds
      | _ -> ())
    tops;
  let tops_a = Array.of_list tops in
  let env = ref ctx.env in
  let at (t : Ast.top) =
    let c = { ctx with env = !env } in
    c.st.here <- (t.loc, t.path);
    c
  in
  let group (members : int list) recursive =
    let fns =
      List.map
        (fun i ->
          let t = tops_a.(i) in
          declare t;
          match fn_view t with
          | Some (name, params, ret, _, attrs, body) ->
              (* a GADT-matching fn's signature tags are registered after the abstract substitution
                 (below), so that an escaping payload is never registered *)
              let gm = Gadt.gadt_matching (at t).env body in
              if gm then ctx.st.defer_tags <- Some [];
              let sg = Fun.protect ~finally:(fun () -> ctx.st.defer_tags <- None) (fun () -> fn_signature (at t) t name params ret) in
              let deferred = if gm then Option.value ~default:[] ctx.st.defer_tags else [] in
              ctx.st.defer_tags <- None;
              (i, t, name, attrs, body, (sg, deferred))
          | None -> assert false)
        members
    in
    let g = ctx.st.group in
    ctx.st.group <- g + 1;
    let fs =
      List.map
        (fun (src, (t : Ast.top), (name : ident), attrs, body, (sg, deferred)) ->
          let ctx = at t in
          let ctx1 = { ctx with level = ctx.level + 1; in_fn = Some name.name } in
          (* a GADT-matching fn or measure (a measure so that its GADT parameter is
             refine/bad-measure): its annotation variables are locally abstract constants
             in the body and contracts; the scheme in Env stays the generalised one *)
          let abstracts =
            if not (Gadt.gadt_matching ctx.env body) then []
            else
              List.fold_left
                (fun acc (n, v) ->
                  match Ty.repr v with
                  | Ty.TVar { contents = Unbound (id, _) } when not (List.exists (fun (_, (id', _)) -> id' = id) acc) ->
                      acc @ [ (n, (id, Ty.abstract n)) ]
                  | _ -> acc)
                [] sg.ftbl
          in
          let sub = List.map (fun (_, (id, p)) -> (id, Ty.TCon (p, []))) abstracts in
          let fparams, fret =
            if sub = [] then (sg.fparams, sg.fret) else (List.map (fun (id, t) -> (id, Ty.subst sub t)) sg.fparams, Ty.subst sub sg.fret)
          in
          let abstracts = List.map (fun (n, (_, p)) -> (n, p)) abstracts in
          let in_abs f =
            let saved = ctx.st.abs_scope in
            ctx.st.abs_scope <- List.map (fun (n, p) -> (n, Ty.TCon (p, []))) abstracts;
            Fun.protect ~finally:(fun () -> ctx.st.abs_scope <- saved) f
          in
          ctx.st.ended_eqs <- [];
          (* a row payload naming an annotation variable would name a constant of this body in a
             file-wide row: type/escape, before the body's own tag uses *)
          (if abstracts <> [] then
             match fn_view t with
             | Some (_, ps, _, ret_loc, _, _) ->
                 row_payload_escapes ctx1 ~loc:ret_loc ~path:(t.path @ [ 4 ]) fret;
                 List.iteri
                   (fun i (((id : ident), _), (_, ty)) -> row_payload_escapes ctx1 ~loc:id.loc ~path:(t.path @ [ 2; i ]) ty)
                   (List.combine ps fparams)
             | None -> ());
          (* the signature's deferred tag uses, now on the substituted payloads: an escaping one
             (reported just above, at its annotation) is not registered *)
          List.iter (fun (c, p, loc, path) -> tag_use ctx1 ~loc ~path c (Option.map (Ty.subst sub) p)) deferred;
          (* the body sees a [(?x : T)] parameter as [(option T)], a defaulted one as [T]; the anonymous
             [()] is never bound. A default is checked against [T] with the earlier parameters in scope. *)
          let plabels = match t.t with Fn { labels; _ } -> labels | _ -> List.map (fun _ -> PNone) fparams in
          unerasable ctx ~loc:t.loc ~path:t.path plabels;
          let env1, bparams, tlabels =
            let env, bps, tls =
              List.fold_left2
                (fun (env, bps, tls) ((id : ident), ty) l ->
                  let tl =
                    match l with
                    | PNone -> Tast.PNone
                    | PLabelled x -> Tast.PLabelled x
                    | POptional (x, None) -> Tast.POptional (x, None)
                    | POptional (x, Some d) -> Tast.POptional (x, Some (in_abs (fun () -> check_expr { ctx1 with env } d ty)))
                  in
                  let bty = body_ty l ty in
                  ((if id.name = "()" then env else Env.bind_local env id bty), (id, bty) :: bps, tl :: tls))
                (ctx.env, [], []) fparams plabels
            in
            (env, List.rev bps, List.rev tls)
          in
          let ret_ast = Option.map (fun (_, _, r, _, _, _) -> r) (fn_view t) in
          let srows =
            match ret_ast with
            | Some r -> sig_rows_of ~kind:"fn" ~who:name.name ~path:(t.path @ [ 4 ]) r fret
            | None -> []
          in
          string_row ctx ~loc:t.loc ~path:t.path name.name (fret :: List.map snd fparams);
          ctx.st.produced <- [];
          ctx.st.sig_rows <- srows;
          let e0 = error_count ctx in
          if List.exists (function Ast.Ensures _ -> true | _ -> false) attrs then
            (match fn_view t with
            | Some (_, params, _, _, _, _) ->
                List.iteri
                  (fun i ((id : ident), _) ->
                    if id.name = "result" then
                      report ctx
                        (Diag.make ~code:"type/reserved-binder" ~span:id.loc ~path:(t.path @ [ 2; i; 0 ])
                           ~fixes:[ hint "rename the parameter, and its uses, to something other than result" ]
                           "parameter result is reserved by (ensures); rename it"))
                  params
            | None -> ());
          let before = !(ctx.diags) in
          let tbody =
            ctx.st.in_measure <- (match t.t with Measure _ -> true | _ -> false);
            Fun.protect ~finally:(fun () -> ctx.st.in_measure <- false) (fun () -> in_abs (fun () -> check_expr { ctx1 with env = env1 } body fret))
          in
          (match fn_view t with
          | Some (_, _, _, ret_loc, _, _) -> return_site ctx ~before ~body ~ret:fret ~loc:ret_loc ~path:(t.path @ [ 4 ])
          | None -> ());
          let contracts =
            List.filter_map
              (fun (a : Ast.attr) ->
                let pred label (s : Sexp.t) env =
                  record_pred { ctx1 with env } s;
                  match Core_parse.expr s with
                  | Ok pe ->
                      let saved = ctx.st.in_pred in
                      Some
                        ( label,
                          Fun.protect
                            ~finally:(fun () -> ctx.st.in_pred <- saved)
                            (fun () -> ctx.st.in_pred <- true; in_abs (fun () -> check_expr { ctx1 with env } pe Ty.bool_)) )
                  | Error ds -> List.iter (report ctx) ds; None
                in
                match a with
                | Requires s -> pred "requires" s env1
                | Ensures s ->
                    pred "ensures" s (Env.bind_local env1 { Ast.name = "result"; mark = None; loc = t.loc; ipath = t.path } fret)
                | Decreases s -> record_pred { ctx1 with env = env1 } s; None
                | _ -> None)
              attrs
          in
          flush_comparisons ctx;
          List.iter (flush_row_open ctx) srows;
          if error_count ctx = e0 then (
            (* the constants of a GADT-matching fn are rigid by construction *)
            if abstracts = [] then rigid ctx ~loc:t.loc ~path:t.path name.name sg.ftbl;
            List.iter (unused_tags ctx ~loc:t.loc) srows);
          ctx.st.sig_rows <- [];
          let rparams, rret = match fn_view t with Some (_, params, ret, _, _, _) -> (List.map snd params, ret) | None -> assert false in
          let labels = tlabels in
          let f =
            { Tast.name = name.name; ml = name.name; params = List.map (fun (id, ty) -> (local_ml id, ty)) bparams; labels;
              ret = fret; body = tbody; scheme = sg.fscheme; recursive; group = g; src = (src, 0); attrs; pure = false;
              rparams; rret; abstracts;
              contracts }
          in
          f)
        fns
    in
    (* each fn's body, then its contract predicates *)
    let defaults_of (f : Tast.fn) = List.filter_map (function Tast.POptional (_, Some d) -> Some d | _ -> None) f.labels in
    let es = finalize_all ctx (List.concat_map (fun (f : Tast.fn) -> (f.body :: List.map snd f.contracts) @ defaults_of f) fs) in
    let rec split es = function
      | [] -> []
      | (f : Tast.fn) :: rest -> (
          match es with
          | body :: es ->
              let n = List.length f.contracts in
              let preds = List.filteri (fun i _ -> i < n) es in
              let es = List.filteri (fun i _ -> i >= n) es in
              let nd = List.length (defaults_of f) in
              let ds = ref (List.filteri (fun i _ -> i < nd) es) in
              let labels =
                List.map
                  (function
                    | Tast.POptional (x, Some _) -> (
                        match !ds with d :: r -> ds := r; Tast.POptional (x, Some d) | [] -> assert false)
                    | l -> l)
                  f.labels
              in
              { f with body; labels; contracts = List.map2 (fun (l, _) p -> (l, p)) f.contracts preds }
              :: split (List.filteri (fun i _ -> i >= nd) es) rest
          | [] -> assert false)
    in
    match (split es fs, List.map (fun i -> tops_a.(i)) members) with
    | [ f ], [ { t = Measure _; _ } ] -> Tast.TMeasure f
    | fs, _ -> Tast.TFn fs
  in
  let item (t : Ast.top) : Tast.top option =
    let ctx = at t in
    match t.t with
    | Fn _ | Measure _ -> None (* placed by Order as a Group *)
    | Pred { name; params; body } ->
        let params, body = logic_top ctx t params body in
        (match List.find_opt (fun (pm, n, _) -> pm = mp0 && n = name.name) ctx.st.preds with
         | Some (_, _, ty) -> ( try Ty.unify ty (Ty.arrows (List.map snd params) Ty.bool_) with _ -> ())
         | None -> ());
        Some (TPred { name = name.name; params; body })
    | Qualifier { name; params; body } ->
        let params, body = logic_top ctx t params body in
        Some (TQualifier { name = name.name; params; body })
    | Invariant { binder = (x, bty); body } ->
        let name = match bty with TName (_, n, _) | TVar n -> n | _ -> "?" in
        let params, body = logic_top ctx t [ (x, bty) ] body in
        Some (TInvariant { name; params; body })
    | Val { name; ty; body; vunchecked; _ } ->
        let ctx1 = { ctx with level = ctx.level + 1 } in
        let tbl = ref [] in
        let ann = resolve_in ctx tbl ~mode:`Quant ~loc:t.loc ~path:t.path ty in
        string_row ctx ~loc:t.loc ~path:t.path name.name [ ann ];
        ctx.st.produced <- [];
        ctx.st.sig_rows <- sig_rows_of ~kind:"val" ~who:name.name ~path:(t.path @ [ 3 ]) ty ann;
        let e0 = error_count ctx in
        let tbody = check_expr ctx1 body ann in
        List.iter (flush_row_open ctx) ctx.st.sig_rows;
        ctx.st.sig_rows <- [];
        let tbody = finalize ctx tbody in
        flush_comparisons ctx;
        let ok = error_count ctx = e0 in
        let scheme =
          if nonexpansive ctx body then (
            if ok then rigid ctx ~loc:t.loc ~path:t.path name.name (List.rev !tbl);
            generalize_at ctx ~loc:t.loc ~path:t.path ctx.level ann)
          else (
            (match unbound_vars ctx ann with
            | _ :: _ when ok ->
                report ctx
                  (Diag.make ~code:"type/ambiguous" ~span:t.loc ~path:t.path ~actual:(Ty.to_string ann)
                     ~fixes:[ hint (Printf.sprintf "annotate %s with a type that has no type variables" name.name) ]
                     (Printf.sprintf
                        "the type %s of %s is not fully determined; its expression is not a value, so it cannot be polymorphic"
                        (Ty.to_string ann) name.name))
            | _ -> ());
            { Ty.vars = []; rvars = []; body = ann })
        in
        declare t;
        Env.add_value ctx.env name.name { scheme; ml_name = name.name; attrs = []; wty = None; origin = `User t.loc; vpath = Env.module_path ctx.env @ [ name.name ] };
        Some (TVal { name = name.name; ml = name.name; ty = ann; rty = ty; body = tbody; unchecked = vunchecked })
    | Type ds ->
        declare t;
        type_decls ctx t ds;
        Some (TType ds)
    | Test (n, body) ->
        claim_test_name ctx t n;
        let tb = check_expr ctx body Ty.bool_ in
        flush_comparisons ctx;
        Some (TTest (n, finalize ctx tb))
    | Example body ->
        (* typed exactly as a test, named by the file's module and its position *)
        let tb = check_expr ctx body Ty.bool_ in
        flush_comparisons ctx;
        let n = use_example_name ctx t in
        claim_test_name ctx t n;
        Some (TTest (n, finalize ctx tb))
    | TestIo (n, body) ->
        claim_test_name ctx t n;
        let env_ty = Ty.TCon ({ modpath = [ "Eio" ]; name = "env" }, []) in
        let tb = check_expr ctx body (Ty.TArrow (Ty.Nolabel, env_ty, Ty.bool_)) in
        flush_comparisons ctx;
        Some (TTestIo (n, finalize ctx tb))
    | Property (n, binds, body) ->
        claim_test_name ctx t n;
        let env1, tbinds =
          List.fold_left
            (fun (env, acc) ((x : ident), g) ->
              let tg = infer_expr ctx g in
              let tx = match Ty.repr tg.ty with TCon ({ modpath = [ "Gen" ]; name = "t" }, [ a ]) -> a | _ -> fresh ctx in
              (Env.bind_local env x tx, (local_ml x, tg) :: acc))
            (ctx.env, []) binds
        in
        let tb = check_expr { ctx with env = env1 } body Ty.bool_ in
        flush_comparisons ctx;
        let tbinds = List.rev tbinds in
        let es = finalize_all ctx (tb :: List.map snd tbinds) in
        let binds = List.map2 (fun (x, _) g -> (x, g)) tbinds (List.tl es) in
        let printers =
          List.map
            (fun (x, (g : Tast.expr)) ->
              let tx = match Ty.repr g.ty with TCon ({ modpath = [ "Gen" ]; name = "t" }, [ a ]) -> a | _ -> g.ty in
              let p = Printer.of_ty ctx.env tx in
              if Printer.has_opaque p then begin
                let fix =
                  match Printer.first_user_opaque ctx.env tx with
                  | Some u -> "derive sexp or show for " ^ u
                  | None -> "use a type with a derived printer"
                in
                report ctx
                  (Diag.make ~code:"test/no-printer" ~span:t.loc ~path:t.path ~fixes:[ hint fix ]
                     (Printf.sprintf "property argument %s : %s has no printer; counterexamples will print as <opaque:%s>" x
                        (Ty.to_string tx) (Ty.to_string tx)))
              end;
              p)
            binds
        in
        Some (TProperty { name = n; binds; body = List.hd es; printers })
    | Open path -> (
        match Env.lookup_module ctx.env path with
        | Some m ->
            let opened = List.sort compare (Hashtbl.fold (fun n _ acc -> n :: acc) m.fields []) in
            List.iter
              (fun n ->
                label_shadowed ctx !env ~loc:t.loc ~path:t.path
                  ~by:(Printf.sprintf "`(open %s)`, whose field `%s`" (String.concat "." path) n) ?opened:(Hashtbl.find_opt m.fields n) n)
              opened;
            env := Env.open_module !env m;
            Some (TOpen (path, (t.loc, t.path)))
        | None ->
            (match path with
            | m :: _ when declared_later ctx "m" m -> later_diag ctx ~loc:t.loc ~path:t.path ~kind:"m" ~key:m (String.concat "." path)
            | _ ->
                report ctx
                  (Diag.make ~code:"type/unbound" ~span:t.loc ~path:t.path
                     ~fixes:[ hint "define the module before opening it" ]
                     (Printf.sprintf "unbound module %s" (String.concat "." path))));
            None)
    | Module _ | ModuleApp _ | Functor _ | Sig _ ->
        declare t;
        !gen_hook ctx.env t;
        !module_hook ctx t
    | Import (path, file_opt) -> (
        let bad_form msg =
          report ctx
            (Diag.make ~code:"parse/bad-form" ~span:t.loc ~path:t.path ~expected:"(import Module (ocaml \"file.nli\"))" msg);
          None
        in
        match (path, file_opt) with
        | _ when Nli.forbidden_module path ->
            (* before the .nli is looked for, with or without (ocaml ..) *)
            report ctx (Nli.forbidden_import ~span:t.loc ~path:t.path (String.concat "." path));
            None
        | _, None -> bad_form "import needs (ocaml \"file.nli\")"
        | [ m ], _ when Hashtbl.mem (Env.prelude ()).modules m ->
            bad_form (Printf.sprintf "`%s` is a prelude module; import the .nli under another name" m)
        | m :: (_ :: _ as rest), Some _ when Hashtbl.mem (Env.prelude ()).modules m ->
            (* the prelude is extended by editing the prelude, never by a user import *)
            report ctx
              (Diag.make ~code:"parse/bad-form" ~span:t.loc ~path:t.path ~expected:"(import Module (ocaml \"file.nli\"))"
                 ~fixes:[ { Diag.title = "import it under another name"; applicability = Hint; kind = None; cls = Local; edits = [] } ]
                 (Printf.sprintf "`%s` is a prelude module; import `%s` under another name" m (String.concat "." rest)));
            None
        | _ :: _, Some _ when List.exists (fun (i : Tast.import) -> i.imodule = String.concat "." path) ctx.st.imports ->
            bad_form (Printf.sprintf "module `%s` is already imported" (String.concat "." path))
        | _ :: _, Some _ when import_overlap ctx path <> None -> bad_form (Option.get (import_overlap ctx path))
        | _ :: _, Some rel -> (
            let full = Nli.import_path ~file:ctx.st.file rel in
            match (try Ok (Source.read full) with Sys_error e -> Error e) with
            | Error e ->
                let reason =
                  let pre = full ^ ": " in
                  if String.starts_with ~prefix:pre e then String.sub e (String.length pre) (String.length e - String.length pre) else e
                in
                bad_form (Printf.sprintf "cannot read %s: %s" rel reason)
            | Ok text -> (
                match Nli.parse ~file:full text with
                | Error ds ->
                    List.iter (report ctx) ds;
                    None
                | Ok items ->
                    List.iter (report ctx) (Nli.optionals_named items);
                    (* a type definition naming a variable outside its head *)
                    List.iter (report ctx) (Nli.head_free_vars items);
                    let root = Env.new_modenv () in
                    Env.load_nli ~prelude_alias:Env.prelude_alias ~origin:(`Import rel) ~modpath:path root items;
                    List.iter
                      (function
                        | Nli.NType { name; attrs; _ } when List.mem Nli.Once attrs ->
                            let pre, n = Env.split_dotted name in
                            ctx.st.once_types <- { Ty.modpath = path @ pre; name = n } :: ctx.st.once_types
                        | _ -> ())
                      items;
                    let ipolicies = Nli.policies ~file:full text in
                    (* two policies of one dialect (all are mssql) over one program *)
                    (match (List.concat_map (fun (i : Tast.import) -> i.ipolicies) ctx.st.imports, ipolicies) with
                    | before, q :: _ when before <> [] ->
                        report ctx
                          (Diag.make ~code:"sql/policy-duplicate" ~span:t.loc ~path:t.path
                             ~fixes:[ { Diag.title = "import one policy per dialect"; applicability = Hint; kind = None; cls = Local; edits = [] } ]
                             (Printf.sprintf "two mssql policies: %s, %s" (String.concat ", " (List.map (fun (x : Sql_policy_item.t) -> x.name) before)) q.Sql_policy_item.name))
                    | _ -> ());
                    ctx.st.imports <- ctx.st.imports @ [ { Tast.imodule = String.concat "." path; inli = rel; iitems = items; isite = (t.loc, t.path); ipolicies } ];
                    ctx.st.nli_refined <- ctx.st.nli_refined @ Env.import_refined_items ~modpath:path items;
                    ctx.st.nli_aliases <- ctx.st.nli_aliases @ Env.import_alias_decls ~modpath:path items;
                    (* attach at the nested path, reusing intermediate modules (Http.Method and Http.Header share one Http) *)
                    (match path with
                    | [ m ] -> Env.add_module ctx.env m root
                    | first :: rest ->
                        let top =
                          match Hashtbl.find_opt ctx.env.cur.modules first with
                          | Some x -> x
                          | None ->
                              let x = Env.new_modenv () in
                              Env.add_module ctx.env first x;
                              x
                        in
                        let rec attach (m : Env.modenv) = function
                          | [ last ] ->
                              Hashtbl.replace m.modules last root;
                              m.order <- m.order @ [ last ]
                          | s :: more -> attach (Env.get_module m [ s ]) more
                          | [] -> ()
                        in
                        attach top rest
                    | [] -> ());
                    None))
        | _ -> bad_form "an imported module needs a name")
    | Require _ -> None
  in
  let seg = Order.segments tops in
  let later_open = Hashtbl.create 8 in
  let saved_open = ctx.st.later_open in
  ctx.st.later_open <- later_open :: saved_open;
  Array.iteri
    (fun i (t : Ast.top) -> match t.t with Fn { name; _ } when seg.(i) > 0 -> Hashtbl.replace later_open ("v:" ^ name.name) () | _ -> ())
    tops_a;
  let steps =
    List.map
      (fun step -> (step, match step with
        | Order.Item i ->
            ctx.st.anchor <- anchor_name tops_a.(i);
            (* entering the next segment: its fns are no longer across an (open) *)
            (match tops_a.(i).t with
            | Open _ ->
                Array.iteri
                  (fun j (t : Ast.top) ->
                    match t.t with
                    | Fn { name; _ } when seg.(j) = seg.(i) + 1 -> Hashtbl.remove later_open ("v:" ^ name.name)
                    | _ -> ())
                  tops_a
            | _ -> ());
            item tops_a.(i)
        | Order.Group { members; recursive; anchor } ->
            ctx.st.anchor <- anchor_name tops_a.(anchor);
            Some (group members recursive)))
      (Order.plan tops)
  in
  ctx.st.later <- saved_later;
  ctx.st.later_open <- saved_open;
  (* each fn's source position against the scope's other checked items (Tast.fn.src): what Erase
     needs to lay the scope out again once its lemmas are gone *)
  let items = List.filter_map (function Order.Item i, Some _ -> Some i | _ -> None) steps in
  let pos (f : Tast.fn) = { f with src = (fst f.src, List.length (List.filter (fun i -> i < fst f.src) items)) } in
  List.filter_map
    (function
      | _, Some (Tast.TFn fs) -> Some (Tast.TFn (List.map pos fs))
      | _, Some (Tast.TMeasure f) -> Some (Tast.TMeasure (pos f))
      | _, t -> t)
    steps
