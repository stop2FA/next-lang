(* Modules, signatures, functors and file signatures (03 §2.4, §4.5).

   A signature is resolved once ([elab_sig]) in a scratch scope where its own types are
   placeholders [TCon ({ modpath = ["$sig"]; name }, args)]. Matching a module against it
   ([match_sig]) maps each placeholder to the module's type of that name: transparently (the
   module's definition, aliases expanded) to check that every value is at least as general as its
   signature type (quantified variables become rigid skolem constants), and opaquely (the
   module's path type, [M.t]) for what the returned modenv exports. The export holds only the
   signature's items; abstract types have no constructors or fields.

   Functors (v0, applicative): the body is checked once at definition with each parameter [X]
   bound to a modenv built from its signature (abstract [X.t]); [(module N (F Arg))] matches
   [Arg] against the parameter's signature keeping [Arg]'s own type definitions (strengthening)
   and re-elaborates the body with [X] bound to that, so [X.t] becomes [Arg.t]. Diagnostics of the
   re-elaboration already reported at the definition (same code and path) are dropped.

   Expression typing stays in [Infer], top-level checking in [Infer_top]: this module calls
   [Infer_top.infer_tops] for bodies and installs [check_top] in [Infer_top.module_hook]
   (Infer_top -> Modules would be a dependency cycle). *)

open Ast
open Infer
open Infer_top

type sigv = Infer.sigv

let sig_path = [ "$sig" ]

(* Replace the signature's placeholder types by [f name args]. Type variables are kept
   physically, so a scheme's quantified ids stay valid. *)
let rec map_sig f t =
  match Ty.repr t with
  | Ty.TCon ({ modpath = [ "$sig" ]; name }, args) -> f name (List.map (map_sig f) args)
  | TCon (p, args) -> Ty.TCon (p, List.map (map_sig f) args)
  | TArrow (l, a, b) -> Ty.TArrow (l, map_sig f a, map_sig f b)
  | TTuple ts -> Ty.TTuple (List.map (map_sig f) ts)
  | TRow r ->
      let v = Ty.view_row r in
      Ty.TRow { tags = List.map (fun (n, p) -> (n, Option.map (map_sig f) p)) v.tags; rest = v.rest }
  | TVar _ as v -> v

let map_scheme f (s : Ty.scheme) = { s with body = map_sig f s.body }

(* ---------- resolving signatures ---------- *)

(* The path of a sig item form, from its name's node: (val x : T) / (macro m) / (type t ..) name
   at item @ [1], (type (t a) ..) at item @ [1; 0]. Items a deriver added (08 §3.4) carry the
   path of the (type t (derive ..)) item they came from, so positions never shift (10 §1). *)
let own_path = function
  | SVal (id, _, _, _) | SLemma (id, _) | SMacro id | SType (id, [], _, _) -> (
      match List.rev id.ipath with _ :: r when id.ipath <> [] -> Some (List.rev r) | _ -> None)
  | SType (id, _ :: _, _, _) -> (
      match List.rev id.ipath with _ :: _ :: r -> Some (List.rev r) | _ -> None)
  | SMeasure (id, _, _) -> (
      match List.rev id.ipath with _ :: r when id.ipath <> [] -> Some (List.rev r) | _ -> None)
  | SInvariant (id, _, _) -> (
      match List.rev id.ipath with _ :: _ :: _ :: r -> Some (List.rev r) | _ -> None)

(* [item_path i]: the positional path of the i-th item form, used only when an item has no own path. *)
let elab_sig0 ctx ~item_path (items : sigitem list) : sigv =
  let scratch = Env.empty_module ~parent:(Some ctx.env) sig_path in
  let c = { ctx with env = scratch } in
  let indexed = List.mapi (fun i it -> (it, match own_path it with Some p -> p | None -> item_path i)) items in
  List.iter
    (function
      | SType (id, ps, None, a), _ ->
          let tparams = List.map (fun _ -> Ty.fresh_id ()) ps in
          let tpath : Ty.path = { modpath = sig_path; name = id.name } in
          if a.sonce then ctx.st.once_types <- tpath :: ctx.st.once_types;
          Env.add_type scratch id.name { tshim = None; tpath; tparams; tdef = `Abstract; tphantom = []; tonce = a.sonce; ttarget = None }
      | _ -> ())
    indexed;
  let defs =
    List.filter_map
      (function
        | SType (tname, tparams, Some tdef, a), p -> Some ({ tname; tparams; tdef; derive = []; tallow = []; tonce = a.sonce }, p) | _ -> None)
      indexed
  in
  (match defs with
  | (d, p) :: _ -> type_decls c { t = Type (List.map fst defs); loc = d.tname.loc; path = p } (List.map fst defs)
  | [] -> ());
  let svals =
    List.filter_map
      (function
        | ((SVal (id, ty, _, _) | SLemma (id, ty)) as it), p ->
            c.st.here <- (id.loc, p);
            Option.iter (fun x -> report c (Nli.optional_named_diag ~span:id.loc ~path:p x)) (Nli.optional_named ty);
            (* a sig val's (affine a) makes [a] once in its type, as in a fn header *)
            let affine = match it with SVal (_, _, _, ab) -> List.concat_map (function Ast.Affine ns -> ns | _ -> []) ab | _ -> [] in
            let saved = c.st.affine_names in
            c.st.affine_names <- affine;
            let t =
              Fun.protect ~finally:(fun () -> c.st.affine_names <- saved) (fun () -> resolve_in c (ref []) ~mode:`Quant ~loc:id.loc ~path:p ty)
            in
            Some (id.name, Ty.generalize c.level t, id.loc)
        | SMeasure (id, params, ret), p -> (
            c.st.here <- (id.loc, p);
            match params with
            | _ :: _ ->
                (* a parametric measure has extra parameters after the matched
                   one; their sorts are validated with the definition the signature matches *)
                let t = resolve_in c (ref []) ~mode:`Quant ~loc:id.loc ~path:p (TArrow (List.map (fun (_, pty) -> (None, pty)) params, ret)) in
                Some (id.name, Ty.generalize c.level t, id.loc)
            | [] ->
                report c
                  (Diag.make ~code:"refine/bad-measure" ~span:id.loc ~path:p
                     ~fixes:[ hint "make the matched structure (a variant, record or list) the first parameter; scalar extras follow it" ]
                     "a measure's first parameter must be a variant, record or list");
                None)
        | _ -> None)
      indexed
  in
  let named = function
    | SType (id, _, _, _), p -> Some ("type", id, p)
    | (SVal (id, _, _, _) | SLemma (id, _)), p -> Some ("val", id, p)
    | SMacro id, p -> Some ("macro", id, p)
    | SMeasure (id, _, _), p -> if List.exists (fun (n, _, _) -> n = id.name) svals then Some ("val", id, p) else None
    | SInvariant _, _ -> None
  in
  let items' = List.filter_map named indexed in
  (* invariants are typed with the sig's measures in scope as functions *)
  let menv =
    List.fold_left
      (fun env (it, _) ->
        match it with
        | SMeasure (id, _, _) -> (
            match List.find_opt (fun (n, _, _) -> n = id.name) svals with
            | Some (_, s, _) -> Env.bind_local_scheme env id s
            | None -> env)
        | _ -> env)
      scratch indexed
  in
  let sinvs =
    List.filter_map
      (function
        | SInvariant (x, xty, body), p ->
            c.st.here <- (x.loc, p);
            let t = resolve_in c (ref []) ~mode:`Quant ~loc:x.loc ~path:p xty in
            let ic = { c with env = Env.bind_local menv x t; level = c.level + 1 } in
            let saved = c.st.in_pred in
            c.st.in_pred <- true;
            let tb = Fun.protect ~finally:(fun () -> c.st.in_pred <- saved) (fun () -> check_expr ic body Ty.bool_) in
            flush_comparisons ic;
            Some (Tast.SigInvariant { binder = (local_ml x, t); wbinder = xty; body = finalize ic tb })
        | _ -> None)
      indexed
  in
  {
    svals;
    stypes =
      List.filter_map
        (function
          | SType (id, ps, d, a) -> Some (id.name, ps, (match d with None -> `Abstract | Some d -> `Def d), a)
          | _ -> None)
        items;
    smacros = List.filter_map (function SMacro id -> Some id.name | _ -> None) items;
    smeasures = List.filter_map (function SMeasure (id, _, _) when List.exists (fun (n, _, _) -> n = id.name) svals -> Some id.name | _ -> None) items;
    slemmas = List.filter_map (function SLemma (id, _) -> Some id.name | _ -> None) items;
    sinvs;
    swritten =
      List.filter_map
        (function
          | SVal (id, ty, _, _) | SLemma (id, ty) -> Some (id.name, ty)
          | SMeasure (id, (_ :: _ as ps), ret) -> Some (id.name, TArrow (List.map (fun ((x : ident), pty) -> (Some x.name, pty)) ps, ret))
          | _ -> None)
        items;
    sorder = List.map (fun (k, (id : ident), _) -> (k, id.name)) items';
    ssites = List.map (fun (_, (id : ident), p) -> (id.name, (id.loc, p))) items';
    senv = Env.current_modenv scratch;
    sattrs =
      List.filter_map
        (function
          | SVal (id, _, _, (_ :: _ as ab)) ->
              Some (id.name, List.filter_map (function Ast.Affine ns -> Some (Nli.Affine ns) | Ast.Borrow ns -> Some (Nli.Borrow ns) | _ -> None) ab)
          | _ -> None)
        items;
  }

(* The names a signature declares are its own in its predicates (the module's, once matched): they
   are not recorded as outer values ([Infer.record_pred]). *)
let elab_sig ctx ~item_path (items : sigitem list) : sigv =
  let saved = ctx.st.pskip in
  ctx.st.pskip <- List.filter_map (function SVal (id, _, _, _) | SMeasure (id, _, _) | SLemma (id, _) -> Some id.name | _ -> None) items @ saved;
  Fun.protect ~finally:(fun () -> ctx.st.pskip <- saved) (fun () -> elab_sig0 ctx ~item_path items)

(* A name [p.n] defined in this scope or an enclosing one, in a table keyed by qualified name. *)
let find_qual find (env : Env.t) p n =
  let rec go prefix =
    match find (String.concat "." (prefix @ p @ [ n ])) with
    | Some x -> Some x
    | None -> ( match List.rev prefix with [] -> None | _ :: r -> go (List.rev r))
  in
  go (Env.module_path env)

let qname ctx (n : ident) = String.concat "." (Env.module_path ctx.env @ [ n.name ])

let unbound ctx ~loc ~path what q fix =
  report ctx (Diag.make ~code:"type/unbound" ~span:loc ~path ~fixes:[ hint fix ] (Printf.sprintf "unbound %s %s" what q))

(* A signature expression; an unknown name is reported (at [ctx.st.here]) and gives [None]. *)
let resolve_sig ?(item_path = fun _ -> []) ctx (se : sigexpr) : sigv option =
  match se with
  | SigInline items -> Some (elab_sig ctx ~item_path items)
  | SigName (p, n) -> (
      match find_qual (Hashtbl.find_opt ctx.st.sigs) ctx.env p n with
      | Some s -> Some s
      | None ->
          let loc, path = ctx.st.here in
          unbound ctx ~loc ~path "signature" (qual p n) "define the signature with (sig Name item*) before its use";
          None)

(* Signature items for the typed AST, in the signature's own scope (unqualified types). *)
let to_tast (sg : sigv) : Tast.sig_item list =
  let local name args = Ty.TCon ({ modpath = []; name }, args) in
  List.filter_map
    (fun (k, n) ->
      match k with
      | "type" ->
          List.find_map
            (fun (m, ps, d, a) ->
              if m = n then Some (Tast.SigType (n, List.length ps, (match d with `Abstract -> None | `Def d -> Some d), a, ps)) else None)
            sg.stypes
      | "val" ->
          List.find_map
            (fun (m, s, _) ->
              if m <> n then None
              else
                let w = Option.value (List.assoc_opt n sg.swritten) ~default:(TVar "_") in
                if List.mem n sg.smeasures then
                  match w with
                  | TArrow ((_ :: _ as ps), r) -> Some (Tast.SigMeasure (n, map_scheme local s, List.map snd ps, r))
                  | _ -> Some (Tast.SigMeasure (n, map_scheme local s, [ TVar "_" ], TVar "_"))
                else
                  let wsite = Option.value (List.assoc_opt n sg.ssites) ~default:(Loc.dummy, []) in
                  Some (Tast.SigVal (n, map_scheme local s, { wty = w; wsite; wlemma = List.mem n sg.slemmas })))
            sg.svals
      | _ -> None)
    sg.sorder
  @ List.map
      (function
        | Tast.SigInvariant ({ binder = x, t; _ } as r) -> Tast.SigInvariant { r with binder = (x, map_sig (fun name args -> local name args) t) }
        | i -> i)
      sg.sinvs

(* a sig val's (affine ..) / (borrow ..) attributes *)
let sig_attrs (sg : sigv) n = Option.value ~default:[] (List.assoc_opt n sg.sattrs)

(* the value's attributes as the signature exports it: its own, its (affine ..) / (borrow ..)
   replaced by the signature's, so a definition is checked against what its signature claims *)
let export_attrs (sg : sigv) n (attrs : Nli.attr list) =
  List.filter (function Nli.Affine _ | Nli.Borrow _ -> false | _ -> true) attrs @ sig_attrs sg n

(* the written type a value exported through [sg] carries: the sig's, when the sig gives it
   (affine ..) / (borrow ..) (so [Env.written_vars] maps the names at a call site), else [dflt] *)
let export_wty (sg : sigv) n dflt = if sig_attrs sg n <> [] then List.assoc_opt n sg.swritten else dflt

(* A functor parameter's modenv: the signature's items, its types under [mpath]
   ([$param.F.X], unique to the functor, printed as [X.t]); values are spelled [X.v]; the
   constructors and fields of its [private] types are private to [X]. *)
let modenv_of_sig ?(vbase = []) ~mpath ~xname (sg : sigv) : Env.modenv =
  let out = Env.new_modenv () in
  let mt = map_sig (fun name args -> Ty.TCon ({ modpath = mpath; name }, args)) in
  List.iter
    (fun (n, _, _, _) ->
      match Hashtbl.find_opt sg.senv.types n with
      | Some (d : Env.tydecl) ->
          let tdef = match d.tdef with `Alias t -> `Alias (mt t) | x -> x in
          Hashtbl.replace out.types n { d with tpath = { modpath = mpath; name = n }; tdef }
      | None -> ())
    sg.stypes;
  (* the functor body is outside the parameter: its [private] types are private to [xname] there *)
  let priv n = if List.exists (fun (m, _, _, (a : Ast.tyattrs)) -> m = n && a.tprivate) sg.stypes then Some xname else None in
  Hashtbl.iter
    (fun c (ci : Env.ctor_info) ->
      Hashtbl.replace out.ctors c { ci with cargs = List.map mt ci.cargs; cresult = mt ci.cresult; cprivate = priv ci.cty })
    sg.senv.ctors;
  Hashtbl.iter
    (fun f (fi : Env.field_info) ->
      Hashtbl.replace out.fields f { fi with fty = mt fi.fty; frecord = mt fi.frecord; fprivate = priv fi.ftype_name })
    sg.senv.fields;
  List.iter
    (fun (n, s, loc) ->
      Hashtbl.replace out.values n
        { scheme = { s with body = mt s.Ty.body }; ml_name = xname ^ "." ^ n;
          attrs = (if List.mem n sg.slemmas then [ Nli.Lemma ] else []) @ sig_attrs sg n; wty = export_wty sg n None; origin = `User loc; vpath = vbase @ [ n ] })
    sg.svals;
  out.order <- List.map snd sg.sorder;
  out

(* ---------- matching ---------- *)

let skolem i = Ty.TCon ({ modpath = [ "$skolem" ]; name = Printf.sprintf "%s#%d" (Ty.var_name i) (i + 1) }, [])

(* Spans and paths of the items a module body defines (struct-side diagnostics). *)
let sites (body : top list) =
  List.concat_map
    (fun (t : top) ->
      match t.t with
      | Fn { name; _ } | Val { name; _ } | Measure { name; _ } -> [ (name.name, (t.loc, t.path)) ]
      | Type ds -> List.map (fun (d : tydecl) -> (d.tname.name, (t.loc, t.path))) ds
      | _ -> [])
    body

(* Match [modenv] against [sg]; diagnostics for the module at [loc]/[path] (default: the node
   being checked), struct items at their [sites]. [strengthen]: export the module's own type
   definitions instead of abstract ones (functor arguments). [owner]: the module's name, when code
   outside it sees the result; the constructors and fields of the signature's [private] types are
   then marked private to it (type/private-ctor). *)
let match_sig ?(strengthen = false) ?owner ?path ?(sites = []) ctx ~loc ~(modenv : Env.modenv) (sg : sigv) : Env.modenv =
  let path = match path with Some p -> p | None -> snd ctx.st.here in
  let out = Env.new_modenv () in
  let sig_site n = Option.value (List.assoc_opt n sg.ssites) ~default:(loc, path) in
  let item_site n = Option.value (List.assoc_opt n sites) ~default:(loc, path) in
  let declared n = let sl, sp = sig_site n in [ (sl, sp, "declared in signature here") ] in
  let missing what n =
    report ctx
      (Diag.make ~code:"type/missing-item" ~span:loc ~path ~secondary:(declared n)
         ~fixes:[ hint (Printf.sprintf "define %s %s in the module" what n) ]
         (Printf.sprintf "the module lacks %s %s, which its signature requires" what n))
  in
  let tys = Hashtbl.create 8 in
  List.iter
    (fun (n, ps, def, _) ->
      let arity = List.length ps in
      match Hashtbl.find_opt modenv.types n with
      | None -> missing "type" n
      | Some (d : Env.tydecl) when List.length d.tparams <> arity ->
          let il, ip = item_site n in
          report ctx
            (Diag.make ~code:"type/arity" ~span:il ~path:ip ~secondary:(declared n)
               ~fixes:[ hint (Printf.sprintf "give type %s %d parameter%s" n arity (if arity = 1 then "" else "s")) ]
               (Printf.sprintf "type %s takes %d parameter%s here, but its signature declares %d" n (List.length d.tparams)
                  (if List.length d.tparams = 1 then "" else "s") arity))
      | Some d ->
          (* once matches exactly, on sealing and on functor application *)
          let sig_once = List.exists (fun (m, _, _, (a : Ast.tyattrs)) -> m = n && a.sonce) sg.stypes in
          if sig_once <> d.tonce then (
            let il, ip = item_site n in
            report ctx
              (Diag.make ~code:"type/once-mismatch" ~span:il ~path:ip ~secondary:(declared n)
                 ~fixes:[ hint (if sig_once then Printf.sprintf "declare it (type %s once ..)" n else Printf.sprintf "drop `once` here or add it to the signature's type %s" n) ]
                 (if sig_once then Printf.sprintf "type %s is once in its signature, but defined without once" n
                  else Printf.sprintf "type %s is once here, but its signature declares it without once" n)));
          let opaque = def = `Abstract && not strengthen in
          Hashtbl.replace tys n (d, opaque);
          Hashtbl.replace out.types n (if opaque then { d with tdef = `Abstract } else d))
    sg.stypes;
  let transparent n args =
    match Hashtbl.find_opt tys n with Some (d, _) -> apply_decl ctx ~loc ~path n d args | None -> sentinel ctx
  in
  (* A type the signature defines must be defined the same way, up to the placeholder mapping:
     same kind, constructors (order, arguments), fields (order, types, mutability) or alias. *)
  let same_def (s0 : Env.tydecl) (d : Env.tydecl) =
    let sk ids = List.mapi (fun i id -> (id, skolem i)) ids in
    let eq_with sa sb a b = Ty.equal (Ty.subst (sa @ sk s0.tparams) (map_sig transparent a)) (Ty.subst (sb @ sk d.tparams) b) in
    let eq = eq_with [] [] in
    let both tbl1 tbl2 k = (Hashtbl.find_opt tbl1 k, Hashtbl.find_opt tbl2 k) in
    match (s0.tdef, d.tdef) with
    | `Variant sc, `Variant dc ->
        sc = dc
        && List.for_all
             (fun c ->
               match both sg.senv.ctors modenv.ctors c with
               | Some (a : Env.ctor_info), Some (b : Env.ctor_info) ->
                   a.cfields = b.cfields && List.length a.cargs = List.length b.cargs && List.for_all2 eq a.cargs b.cargs
               | _ -> false)
             sc
    | `Record sf, `Record df ->
        sf = df
        && List.for_all
             (fun f ->
               match both sg.senv.fields modenv.fields f with
               | Some (a : Env.field_info), Some (b : Env.field_info) -> a.fmutable = b.fmutable && eq a.fty b.fty
               | _ -> false)
             sf
    | `Gadt sc, `Gadt dc ->
        (* constructor variables are renamed consistently: each side's [cparams] map positionally
           (order of first occurrence) to shared fresh rigid constants *)
        sc = dc
        && List.for_all
             (fun c ->
               match both sg.senv.ctors modenv.ctors c with
               | Some (a : Env.ctor_info), Some (b : Env.ctor_info)
                 when List.length a.cparams = List.length b.cparams && List.length a.cargs = List.length b.cargs ->
                   let shared = List.map (fun _ -> Ty.TCon (Ty.abstract "c", [])) a.cparams in
                   let sa = List.combine a.cparams shared and sb = List.combine b.cparams shared in
                   List.for_all2 (eq_with sa sb) a.cargs b.cargs && eq_with sa sb a.cresult b.cresult
               | _ -> false)
             sc
    | `Alias a, `Alias b -> eq a b
    | `Alias a, _ -> eq a (Ty.TCon (d.tpath, List.map snd (sk d.tparams)))
    | _ -> false
  in
  let sig_private n = List.exists (fun (m, _, _, (a : Ast.tyattrs)) -> m = n && a.tprivate) sg.stypes in
  (* the module's type [n] is private to some other module where this match is checked *)
  let private_here n =
    Hashtbl.fold (fun _ (ci : Env.ctor_info) acc -> acc || (ci.cty = n && ci.cprivate <> None)) modenv.ctors false
    || Hashtbl.fold (fun _ (fi : Env.field_info) acc -> acc || (fi.ftype_name = n && fi.fprivate <> None)) modenv.fields false
  in
  List.iter
    (fun (n, _, def, _) ->
      match (def, Hashtbl.find_opt tys n, Hashtbl.find_opt sg.senv.types n) with
      | `Def _, Some (d, _), Some s0 when not (same_def s0 d) ->
          let il, ip = item_site n in
          report ctx
            (Diag.make ~code:"type/mismatch" ~span:il ~path:ip ~secondary:(declared n)
               ~fixes:[ hint (Printf.sprintf "define type %s exactly as its signature does" n) ]
               (Printf.sprintf "type %s is defined differently here than in its signature" n))
      | `Def _, Some _, Some _ when (not (sig_private n)) && private_here n ->
          (* 11 §6: code that sees the type as non-private (a functor body) could construct it *)
          let il, ip = item_site n in
          report ctx
            (Diag.make ~code:"type/mismatch" ~span:il ~path:ip ~secondary:(declared n)
               ~fixes:[ hint (Printf.sprintf "declare type %s private in the signature, or pass a module whose type %s is not private" n n) ]
               (Printf.sprintf "type %s is private here, but its signature defines it without private" n))
      | _ -> ())
    sg.stypes;
  let exported n args =
    match Hashtbl.find_opt tys n with
    | Some (d, true) -> Ty.TCon (d.tpath, args)
    | Some _ -> transparent n args
    | None -> sentinel ctx
  in
  (* A type the signature defines keeps its constructors and fields outside, typed as the
     SIGNATURE gives them (its opaque types stay opaque: [C : u -> u t] with [u] abstract, as the
     emitted OCaml sig says), not as the body expands them. Without a signature copy (a definition
     that differs, already reported) the body's stands in. *)
  Hashtbl.iter
    (fun n ((_ : Env.tydecl), opaque) ->
      if not opaque then (
        let priv = if List.exists (fun (m, _, _, (a : Ast.tyattrs)) -> m = n && a.tprivate) sg.stypes then owner else None in
        Hashtbl.iter
          (fun c (ci : Env.ctor_info) ->
            if ci.cty = n then
              Hashtbl.replace out.ctors c
                { (match Hashtbl.find_opt sg.senv.ctors c with
                  | Some (si : Env.ctor_info) when si.cty = n && not strengthen ->
                      { si with cargs = List.map (map_sig exported) si.cargs; cresult = map_sig exported si.cresult }
                  | _ -> ci)
                  with cprivate = priv })
          modenv.ctors;
        Hashtbl.iter
          (fun f (fi : Env.field_info) ->
            if fi.ftype_name = n then
              Hashtbl.replace out.fields f
                { (match Hashtbl.find_opt sg.senv.fields f with
                  | Some (si : Env.field_info) when si.ftype_name = n && not strengthen ->
                      { si with fty = map_sig exported si.fty; frecord = map_sig exported si.frecord }
                  | _ -> fi)
                  with fprivate = priv })
          modenv.fields))
    tys;
  List.iter
    (fun (n, (sch : Ty.scheme), sloc) ->
      let export = map_scheme exported sch in
      match Hashtbl.find_opt modenv.values n with
      | None ->
          missing "val" n;
          (* the signature's type stands in, so uses do not cascade *)
          Hashtbl.replace out.values n { scheme = export; ml_name = n; attrs = (if List.mem n sg.slemmas then [ Nli.Lemma ] else []) @ sig_attrs sg n; wty = export_wty sg n None; origin = `User sloc; vpath = [] }
      | Some vi ->
          (* 06 §5: a signature's lemma is defined by a lemma, and a lemma is exported only as one *)
          let lemma_def = List.mem Nli.Lemma vi.attrs and lemma_sig = List.mem n sg.slemmas in
          if lemma_def <> lemma_sig then (
            let il, ip = item_site n in
            report ctx
              (Diag.make ~code:"type/mismatch" ~span:il ~path:ip ~secondary:(declared n)
                 ~fixes:[ hint (if lemma_sig then Printf.sprintf "define %s with (lemma ..)" n else Printf.sprintf "declare %s in the signature with (lemma ..), not (val ..)" n) ]
                 (if lemma_sig then Printf.sprintf "%s is a lemma in its signature, but defined as a value" n
                  else Printf.sprintf "%s is a lemma, but its signature declares it as a val" n)));
          let want = Ty.subst (List.mapi (fun i id -> (id, skolem i)) sch.vars) (map_sig transparent sch.body) in
          let have = Ty.instantiate (ctx.level + 1) vi.scheme in
          (* a difference in labels only names the labels of both sides;
             decided before unifying (pure: on copies) *)
          let label_clause =
            if not (Ty.labels_differ_only want have) then None
            else
              let names1 =
                match List.assoc_opt n sg.swritten with
                | Some (Ast.TArrow (args, _)) -> List.map (fun (nm, _) -> match Ast.lbl_of_name nm with Nolabel -> nm | _ -> None) args
                | _ -> []
              in
              let names2 = List.map Option.some (Option.value (Hashtbl.find_opt ctx.st.fn_pnames (Env.user_vpath vi)) ~default:[]) in
              let s, d = Infer.label_lists ~names1 ~names2 want have in
              if s = d then None else Some (s, d)
          in
          (match unify_res ctx ~expected:want ~actual:have with
          | Ok () -> ()
          | Error _ when label_clause <> None ->
              let s, d = Option.get label_clause in
              let il, ip = item_site n in
              report ctx
                (Diag.make ~code:"type/mismatch" ~span:il ~path:ip ~secondary:(declared n) ~expected:(Ty.to_string export.body) ~actual:(Ty.to_string vi.scheme.body)
                   ~fixes:[ hint "write the same labels in the signature and the definition" ]
                   (Printf.sprintf "`%s` has labels %s in the signature and %s in its definition; write the same labels in both" n s d))
          | Error _ ->
              let il, ip = item_site n in
              let exp = Ty.to_string export.body and act = Ty.to_string vi.scheme.body in
              report ctx
                (Diag.make ~code:"type/mismatch" ~span:il ~path:ip ~secondary:(declared n) ~expected:exp ~actual:act
                   ~fixes:[ hint (Printf.sprintf "make %s at least as general as its signature type %s" n exp) ]
                   (Printf.sprintf "%s has type %s, but its signature requires %s" n act exp)));
          (* a sig val's (affine ..)/(borrow ..) are its definition's, exactly *)
          (let names f attrs = List.sort_uniq compare (List.concat_map f attrs) in
           let strip x = if String.length x > 1 && (x.[0] = '~' || x.[0] = '?') then String.sub x 1 (String.length x - 1) else x in
           let aff = names (function Nli.Affine ns -> ns | _ -> []) and bor = names (function Nli.Borrow ns -> List.map strip ns | _ -> []) in
           let sa = sig_attrs sg n in
           if aff sa <> aff vi.attrs || bor sa <> bor vi.attrs then
             let text attrs =
               match
                 (if aff attrs = [] then [] else [ "(affine " ^ String.concat " " (aff attrs) ^ ")" ])
                 @ if bor attrs = [] then [] else [ "(borrow " ^ String.concat " " (bor attrs) ^ ")" ]
               with
               | [] -> "unmarked"
               | xs -> String.concat " " xs
             in
             let il, ip = item_site n in
             report ctx
               (Diag.make ~code:"type/once-mismatch" ~span:il ~path:ip ~secondary:(declared n)
                  ~fixes:[ hint "write the same (affine ..) and (borrow ..) in the signature and the definition" ]
                  (Printf.sprintf "`%s` is %s in its signature but %s in its definition" n (Nli.clip 50 (text sa)) (Nli.clip 50 (text vi.attrs)))));
          Hashtbl.replace out.values n { vi with scheme = export; attrs = export_attrs sg n vi.attrs; wty = export_wty sg n (if Env.affine vi <> [] || Env.borrow vi <> [] then None else vi.wty) })
    sg.svals;
  Hashtbl.iter (fun n vi -> if not (Hashtbl.mem out.values n) then Hashtbl.replace out.hidden n vi) modenv.values;
  (* definition order, for macro templates resolving names of enclosing modules (Env.lookup_defsite) *)
  Hashtbl.iter (Hashtbl.replace out.stamps) modenv.stamps;
  List.iter
    (fun n ->
      match Hashtbl.find_opt modenv.macros n with
      | Some m -> Hashtbl.replace out.macros n m
      | None -> missing "macro" n)
    sg.smacros;
  out.order <- List.map snd sg.sorder;
  out

(* ---------- modules and functors ---------- *)

(* The macros defined in the module of [env] (removed by expansion), for (macro m) sig items. *)
let fill_macros ctx env =
  List.iter
    (fun (mp, (m : Macro.t)) -> if mp = Env.module_path env then Hashtbl.replace (Env.current_modenv env).macros m.name m)
    ctx.st.macro_defs

(* A scope over [parent] where the parameters [binds] of functor [fq] are visible, as [X] and under
   their unique type path [$param.fq.X] (so [type_home] finds [X.t]). *)
let param_scope ~(parent : Env.t) ~fq binds =
  let ps = Env.empty_module ~parent:(Some parent) (Env.module_path parent) in
  let cur = Env.current_modenv ps in
  let f = Env.get_module cur [ "$param"; fq ] in
  List.iter
    (fun (x, m) ->
      Hashtbl.replace cur.modules x m;
      Hashtbl.replace f.modules x m)
    binds;
  ps

(* Check a functor body as the module [name] of the current scope, inside the parameter scope [ps]
   (where the module itself is visible too), and match it against the result signature [rsig]
   resolved in [ps]. *)
let elab_body ctx ~(ps : Env.t) ~name ~rsig ~loc ~path body =
  let child = Env.empty_module ~parent:(Some ps) (Env.module_path ctx.env @ [ name ]) in
  Hashtbl.replace (Env.current_modenv ps).modules name (Env.current_modenv child);
  fill_macros ctx child;
  let sgv = Option.map (fun (items, p) -> elab_sig { ctx with env = ps } ~item_path:(fun k -> p @ [ k + 1 ]) items) rsig in
  let tbody = infer_tops { ctx with env = child } body in
  let m = Env.current_modenv child in
  let m = match sgv with Some s -> match_sig ctx ~owner:(String.concat "." (Env.module_path ctx.env @ [ name ])) ~loc ~path ~sites:(sites body) ~modenv:m s | None -> m in
  (tbody, m, sgv)

(* a root module (or functor, or functor application) named like a prelude module would answer, in the
   checker, for the prelude's own type names (a prelude signature resolves in that module, builtins such
   as [int] included); refused as a clash with an import is. A nested module may reuse the name. *)
let prelude_clash ctx ~loc ~path name =
  if Env.module_path ctx.env = [] && Hashtbl.mem (Env.prelude ()).modules name then
    report ctx (Diag.make ~code:"parse/bad-form" ~span:loc ~path (Printf.sprintf "`%s` is a prelude module; a root module cannot take its name" name))

let check_module ctx (top : top) : Tast.top =
  let loc = top.loc and path = top.path in
  match top.t with
  | Module { name; sg; body } ->
      let sgv = Option.map (elab_sig ctx ~item_path:(fun k -> path @ [ 2; k + 1 ])) sg in
      if
        Hashtbl.mem (Env.current_modenv ctx.env).modules name.name
        && List.exists (fun (i : Tast.import) -> i.imodule = name.name || String.starts_with ~prefix:(name.name ^ ".") i.imodule) ctx.st.imports
      then
        report ctx
          (Diag.make ~code:"parse/bad-form" ~span:loc ~path
             (Printf.sprintf "module `%s` is an imported module; rename one of them" name.name));
      prelude_clash ctx ~loc ~path name.name;
      let child = Env.empty_module ~parent:(Some ctx.env) (Env.module_path ctx.env @ [ name.name ]) in
      Env.add_module ctx.env name.name (Env.current_modenv child);
      fill_macros ctx child;
      let tbody = infer_tops { ctx with env = child } body in
      Option.iter
        (fun s ->
          let m = match_sig ctx ~owner:(qname ctx name) ~loc ~path ~sites:(sites body) ~modenv:(Env.current_modenv child) s in
          Hashtbl.replace (Env.current_modenv ctx.env).modules name.name m)
        sgv;
      TModule { name = name.name; ml = name.name; sg = Option.map to_tast sgv; body = tbody; site = (loc, path) }
  | Functor { name; params; sg; body } ->
      prelude_clash ctx ~loc ~path name.name;
      let ps =
        List.mapi
          (fun i ((x : ident), se) ->
            let signame = match se with SigName (p, n) -> Some (qual p n) | SigInline _ -> None in
            (x, signame, resolve_sig ctx ~item_path:(fun k -> path @ [ 2; i; 2; k + 1 ]) se))
          params
      in
      let rsig = Option.map (fun items -> (items, path @ [ 3 ])) sg in
      if List.exists (fun (_, _, s) -> Option.is_none s) ps then (
        (* reported by resolve_sig; applications of F stay silent *)
        Hashtbl.replace ctx.st.unbound ("functor:" ^ qname ctx name) Ty.unit_;
        TFunctor { name = name.name; ml = name.name; params = []; sg = None; body = []; site = (loc, path) })
      else
        let ps = List.map (fun (x, n, s) -> (x, n, Option.get s)) ps in
        let fq = qname ctx name in
        let binds =
          List.map (fun ((x : ident), _, s) -> (x.name, modenv_of_sig ~vbase:(Env.module_path ctx.env @ [ name.name; x.name ]) ~mpath:[ "$param"; fq; x.name ] ~xname:x.name s)) ps
        in
        List.iter
          (fun (_, (m : Env.modenv)) ->
            Hashtbl.iter
              (fun _ (d : Env.tydecl) ->
                if d.tonce then ctx.st.once_types <- d.tpath :: ctx.st.once_types;
                match d.tdef with
                | `Gadt _ -> ctx.st.gadt_heads <- String.concat "." (d.tpath.modpath @ [ d.tpath.name ]) :: ctx.st.gadt_heads
                | _ -> ())
              m.types)
          binds;
        let tbody, _, sgv = elab_body ctx ~ps:(param_scope ~parent:ctx.env ~fq binds) ~name:name.name ~rsig ~loc ~path body in
        Hashtbl.replace ctx.st.functors fq { fn_params = ps; fn_sig = rsig; fn_body = body; fn_env = ctx.env };
        TFunctor
          { name = name.name; ml = name.name; params = List.map (fun ((x : ident), n, s) -> (x.name, n, to_tast s)) ps;
            sg = Option.map to_tast sgv; body = tbody; site = (loc, path) }
  | ModuleApp { name; functor_ = (fp, fname) as functor_; arg = (ap, an) as arg } ->
      prelude_clash ctx ~loc ~path name.name;
      (match (find_qual (Hashtbl.find_opt ctx.st.functors) ctx.env fp fname, Env.lookup_module ctx.env (ap @ [ an ])) with
      | None, _ ->
          if find_qual (fun k -> Hashtbl.find_opt ctx.st.unbound ("functor:" ^ k)) ctx.env fp fname = None then
            unbound ctx ~loc ~path "functor" (qual fp fname) "define the functor with (functor F ((X : S)) top*) before applying it"
      | Some _, None -> unbound ctx ~loc ~path "module" (qual ap an) "define the argument module before the application"
      | Some def, Some argm -> (
          match def.fn_params with
          | [ ((x : ident), _, s) ] ->
              let xm = match_sig ~strengthen:true ctx ~loc ~path ~modenv:argm s in
              (* The body was checked once against the abstract parameter, so instantiating it cannot
                 newly fail: re-elaborate with scratch file tables and drop its diagnostics. *)
              let st = ctx.st in
              let scratch =
                { st with row_tags = Hashtbl.copy st.row_tags; type_sites = Hashtbl.copy st.type_sites;
                          unbound = Hashtbl.copy st.unbound; sigs = Hashtbl.copy st.sigs; functors = Hashtbl.copy st.functors;
                          test_names = Hashtbl.copy st.test_names; example_uses = Hashtbl.copy st.example_uses }
              in
              let dctx = { ctx with diags = ref []; st = scratch } in
              let fq = String.concat "." (fp @ [ fname ]) in
              let ps = param_scope ~parent:def.fn_env ~fq [ (x.name, xm) ] in
              let _, m, _ = elab_body dctx ~ps ~name:name.name ~rsig:def.fn_sig ~loc ~path def.fn_body in
              st.sentinels <- scratch.sentinels;  (* a superset: N's types may hold the scratch's sentinels *)
              st.typedefs <- scratch.typedefs;  (* N.s types, at N.s paths *)
              (* N.t once types, at N paths (the Once pass's [decl]); the body's
                 uvals, let_gen, annots and pat_types are keyed by the functor body's sites, which
                 the definition's own elaboration already recorded, so they stay in the scratch *)
              st.once_types <- scratch.once_types;
              Env.add_module ctx.env name.name m
          | ps ->
              let k = List.length ps in
              report ctx
                (Diag.make ~code:"type/arity" ~span:loc ~path
                   ~fixes:[ hint "apply the functor to one module per parameter" ]
                   (Printf.sprintf "functor %s takes %d parameter%s, 1 given" (qual fp fname) k (if k = 1 then "" else "s")))));
      TModuleApp { name = name.name; ml = name.name; functor_; arg; site = (loc, path) }
  | _ -> invalid_arg "Modules.check_module"

let check_top ctx (top : top) : Tast.top option =
  match top.t with
  | Sig { name; items } ->
      let sg = elab_sig ctx ~item_path:(fun i -> top.path @ [ i + 2 ]) items in
      Hashtbl.replace ctx.st.sigs (qname ctx name) sg;
      Some (TSig { name = name.name; ml = name.name; items = to_tast sg; site = (top.loc, top.path) })
  | Module _ | ModuleApp _ | Functor _ -> Some (check_module ctx top)
  | _ -> None

let () = module_hook := check_top

(* ---------- files ---------- *)

(* The file signature [s] (the file's first form, 03 §2.4), matched against the whole file at the end. *)
let register_file_sig ctx (s : top) items ~body : Tast.sig_item list =
  ctx.st.here <- (s.loc, s.path);
  let sg = elab_sig ctx ~item_path:(fun i -> s.path @ [ i + 2 ]) items in
  ignore (match_sig ctx ~loc:s.loc ~path:s.path ~sites:(sites body) ~modenv:(Env.current_modenv ctx.env) sg);
  to_tast sg

let infer_file ?(strict = false) ?site ?call_span ?marks ?macro_defs ~file ~src ~module_name (tops : top list) : Tast.file * Diag.t list =
  (* the module name is always the file's (11 §5); the sig's own name only names the .mli source *)
  let fsig, rest =
    match tops with
    (* the first SOURCE form (tops are pathed from their source index): a defmacro before the
       sig is removed by expansion but still comes first *)
    | ({ t = Sig { items; _ }; path = [ 0 ]; _ } as s) :: rest -> (Some (s, items), rest)
    | _ -> (None, tops)
  in
  let example_site p (l : Loc.span) =
    match (site, call_span) with
    | Some site, Some call_span -> (
        match Option.bind (site p) (fun (_, cp) -> call_span cp) with
        | Some (c : Loc.span) when not (c.file = l.file && c.start.off <= l.start.off && l.stop.off <= c.stop.off) -> c
        | _ -> l)
    | _ -> l
  in
  let ctx = make_ctx ~strict ?marks ?macro_defs ~example_site ~file ~src ~module_name () in
  fill_macros ctx ctx.env;
  let ttops = infer_tops ctx rest in
  (* once every import is resolved, the program's user .nli files agree on (paid n) per shim *)
  List.iter (report ctx) (Nli.paid_conflicts (List.map (fun (i : Tast.import) -> (i.iitems, String.split_on_char '.' i.imodule)) ctx.st.imports));
  let file_sig = Option.map (fun (s, items) -> register_file_sig ctx s items ~body:rest) fsig in
  let require_sites =
    List.concat_map (fun (t : top) -> match t.t with Require ls -> List.map (fun l -> (l, (t.loc, t.path))) ls | _ -> []) tops
  in
  let requires = List.map fst require_sites in
  let sig_site = Option.map (fun ((s : top), _) -> (s.loc, s.path)) fsig in
  let binders = List.map (fun (i : ident) -> (Infer.local_ml i, i.loc, i.ipath)) (Ast.binders tops) in
  let macro_internal = List.sort_uniq (fun (p, n, _) (q, m, _) -> compare (p, n) (q, m)) ctx.st.macro_internal in
  let file : Tast.file =
    { module_name; file_sig; tops = ttops; requires; require_sites; sig_site; binders; macro_internal;
     typedefs = List.rev ctx.st.typedefs; gadt_heads = List.sort_uniq compare ctx.st.gadt_heads; pnames = List.rev ctx.st.pnames; annots = List.rev ctx.st.annots;
     imports = ctx.st.imports; once_types = List.rev (List.filter (fun (p : Ty.path) -> p.modpath <> sig_path) ctx.st.once_types); nli_refined = ctx.st.nli_refined; nli_aliases = ctx.st.nli_aliases; lint_decls = Lint.decls tops; uvals = ctx.st.uvals; pat_types = List.rev ctx.st.pat_types; let_gen = ctx.st.let_gen }
  in
  let diags = List.rev !(ctx.diags) in
  (* the expression lints only over a tree that typed *)
  (file, diags @ Lint.run ~strict ?site ?call_span ~typed:(not (List.exists Diag.is_error diags)) file)
