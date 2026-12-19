(* Runtime instrumentation: see instrument.mli. *)

open Tast

(* ---------- refinement predicates as program expressions (06 §8) ---------- *)

(* What a predicate may name at run time, collected from the tops in scope (qualified spellings for
   what a nested module holds): measures (their result type), the measures a sig hides from clients
   (abstract: no executable form outside the module), logic constants, and preds (inlined). *)
type scope = {
  ms : (string * Ty.t) list;
  abstract : string list;
  consts : (string * int) list;
  preds : (string * ((string * Ty.t) list * expr)) list;
}

(* [aliases]: every type declaration of the file by path, (its module, parameters, written body) for
   an alias; [mp]: the module being instrumented. *)
type ctx = {
  sc : scope;
  tydefs : Tydefs.t;
  skips : Diag.t list ref;
  counter : int ref;
  bounds : (string * Boundary.t) list;
  aliases : (string list, string list * string list * Ast.ty option) Hashtbl.t;
  mp : string list;
  in_pred : bool;  (* instrumenting a predicate (a contract or an assert): only there does a name denote a pred *)
  bound : string list;  (* the local binders in scope (ml names): a value of a pred's name shadows the pred (Infer) *)
}

let fresh c base = incr c.counter; Printf.sprintf "%s%d" base !(c.counter)

let node ~(at : Sexp.t) ty e : expr = { e; ty; loc = at.span; path = at.path }
let var ~at ?(path = []) ?(pure = true) ml ty = node ~at ty (Var { ml; path; pure; def = None; nli = None; lemma = false })

(* The prelude measures run as the functions they abbreviate (the logic-transparent table of 06 §2.3);
   [alen] of an [iarray] ([arg], the argument's type) is [Iarray.length], whose OCaml name is its shim. *)
let is_iarray (t : Ty.t) = match Ty.repr t with TCon ({ modpath = []; name = "iarray" }, _) -> true | _ -> false

let transparent ?arg = function
  | "len" | "List.length" -> Some ([ "List" ], "List.length", true)
  | "alen" when Option.fold ~none:false ~some:is_iarray arg -> Some ([ "Iarray" ], "Nl_rt.Iarray.length", true)
  | "Iarray.length" -> Some ([ "Iarray" ], "Nl_rt.Iarray.length", true)
  | "alen" | "Array.length" -> Some ([ "Array" ], "Array.length", false)
  | "slen" | "String.length" -> Some ([ "String" ], "String.length", true)
  | _ -> None

let comparison = [ "="; "<>"; "<"; "<="; ">"; ">=" ]
let min_int = -4611686018427387904
let max_int = 4611686018427387903

(* Why a predicate cannot run: an abstract measure (06 §8), or a name that denotes nothing
   executable in scope (a typo the refinement checker reports as refine/bad-pred, or a name a
   parameter shadows). *)
type why = Abstract of string | Other of string

let other fmt = Printf.ksprintf (fun s -> Error (Other s)) fmt

(* The quantifier sugar of a contract, assert or pred body runs as the list
   functions it reads as: [List.for_all], [List.exists], and a sum as [List.fold_left (fun a x -> a + e) 0 l].
   [f] is the head, [xs] the arguments already rewritten. *)
let quant_app c (f : expr) (xs : expr list) : expr_desc option =
  match (f.e, xs) with
  | Var { ml = ("%forall" | "%exists") as q; _ }, _ ->
      let ml = if q = "%forall" then "List.for_all" else "List.exists" in
      Some (App ({ f with e = Var { ml; path = [ "List" ]; pure = true; def = None; nli = None; lemma = false } }, xs))
  | Var { ml = "%sum"; _ }, [ lam; l ] ->
      let elt = match Ty.repr lam.ty with TArrow (_, a, _) -> a | _ -> Ty.int_ in
      let mk ty d : expr = { e = d; ty; loc = f.loc; path = f.path } in
      let v ml ty = mk ty (Var { ml; path = []; pure = true; def = None; nli = None; lemma = false }) in
      let acc = fresh c "rc_acc" and y = fresh c "rc_elt" in
      let plus = v "+" (Ty.arrows [ Ty.int_; Ty.int_ ] Ty.int_) in
      let body = mk Ty.int_ (App (plus, [ v acc Ty.int_; mk Ty.int_ (App (lam, [ v y elt ])) ])) in
      let folder = mk (Ty.arrows [ Ty.int_; elt ] Ty.int_) (Lambda ([ (acc, Ty.int_); (y, elt) ], body)) in
      let fold = { (v "List.fold_left" (Ty.arrows [ folder.ty; Ty.int_; l.ty ] Ty.int_)) with e = Var { ml = "List.fold_left"; path = [ "List" ]; pure = true; def = None; nli = None; lemma = false } } in
      Some (App (fold, [ folder; mk Ty.int_ (Lit (LInt 0)); l ]))
  | _ -> None

(* Substitute [sub] (parameter -> expression) in a pred body and inline the preds it calls; the
   body is the typed predicate grammar, anything else is left alone. A quantifier's lambda gets a
   fresh binder (an argument may be a variable of the same name) and runs as [quant_app]. *)
let rec inline c sub (e : expr) : expr =
  let go = inline c sub in
  match e.e with
  | Lambda (ps, b) ->
      let ps' = List.map (fun (p, t) -> (p, fresh c "rc_q", t)) ps in
      let sub' =
        List.map (fun (p, n, t) -> (p, { b with e = Var { ml = n; path = []; pure = true; def = None; nli = None; lemma = false }; ty = t })) ps'
        @ List.filter (fun (k, _) -> not (List.mem_assoc k ps)) sub
      in
      { e with e = Lambda (List.map (fun (_, n, t) -> (n, t)) ps', inline c sub' b) }
  | App (({ e = Var { ml = "%forall" | "%exists" | "%sum"; _ }; _ } as f), args) -> (
      let args = List.map go args in
      match quant_app c f args with Some d -> { e with e = d } | None -> { e with e = App (f, args) })
  | Var { ml; path = []; _ } -> ( match List.assoc_opt ml sub with Some x -> x | None -> e)
  | App ({ e = Var { ml; path = []; _ }; _ }, args) when List.mem_assoc ml c.sc.preds && not (List.mem_assoc ml sub) ->
      expand c e ml (List.map go args)
  | App (f, args) -> { e with e = App (go f, List.map go args) }
  | If (a, b, k) -> { e with e = If (go a, go b, go k) }
  | Field (x, n, m, p) -> { e with e = Field (go x, n, m, p) }
  | Div (a, b) -> { e with e = Div (go a, go b) }
  | Rem (a, b) -> { e with e = Rem (go a, go b) }
  | _ -> e

(* A call of pred [name] on [args]: its body with the parameters replaced by atomic arguments, or
   bound (once, to a fresh name) to the others. *)
and expand c (call : expr) name args : expr =
  let params, body = List.assoc name c.sc.preds in
  let atomic (a : expr) = match a.e with Var _ | Lit _ -> true | _ -> false in
  let bound =
    List.map2
      (fun (p, _) (a : expr) ->
        if atomic a then (p, a, None)
        else
          let n = fresh c "rc_p" in
          (p, { a with e = Var { ml = n; path = []; pure = false; def = None; nli = None; lemma = false } }, Some (n, a)))
      params args
  in
  let body = inline c (List.map (fun (p, a, _) -> (p, a)) bound) body in
  List.fold_right
    (fun (_, _, b) k -> match b with Some (n, a) -> { call with e = Let ([ (PVar n, a) ], k); ty = k.ty } | None -> k)
    bound body

let field_ty c (r : Ty.t) f =
  match Ty.repr r with
  | Ty.TCon (p, targs) when not (Ty.is_abstract p) -> (
      match Tydefs.find c.tydefs (Ty.path_to_string p) with
      | Some { ddef = `Record fs; dparams; _ } when List.compare_lengths dparams targs = 0 -> (
          match List.find_opt (fun (n, _, _) -> n = f) fs with
          | Some (_, t, false) -> Ok (Ty.subst (List.combine dparams targs) t)
          | Some (_, _, true) -> other "mutable field `%s`" f
          | None -> other "no field `%s`" f)
      | _ -> other "no record type for field `%s`" f)
  | _ -> other "no record type for field `%s`" f

(* [vars]: the binders in scope with the expression each denotes. *)
let rec exec c vars (s : Sexp.t) : (expr, why) result =
  let ( let* ) = Result.bind in
  let ints l = List.map (fun n -> node ~at:s Ty.int_ (Lit (LInt n))) l in
  match s.node with
  | Atom ((Bool | Ident), ("true" | "false" as b)) -> Ok (node ~at:s Ty.bool_ (Lit (LBool (b = "true"))))
  | Atom (Int, n) -> (
      match Sexp.int_value n with Some n -> Ok (node ~at:s Ty.int_ (Lit (LInt n))) | None -> other "literal %s" n)
  | Atom (Ident, x) -> (
      match (List.assoc_opt x vars, List.assoc_opt x c.sc.consts) with
      | Some e, _ -> Ok e
      | None, Some _ ->
          (* by name, never the literal: OCaml scoping then agrees with Infer's (an open can rebind it) *)
          let path, ml = match List.rev (String.split_on_char '.' x) with m :: (_ :: _ as r) -> (List.rev r, m) | _ -> ([], x) in
          Ok (var ~at:s ~path ~pure:false ml Ty.int_)
      | None, None -> other "`%s` is not bound" x)
  | List (Paren, [ { node = Atom (Ident, "."); _ }; r; { node = Atom (Ident, f); _ } ]) ->
      let fpath, f = Env.split_label f in
      let* r = exec c vars r in
      let* ty = field_ty c r.ty f in
      Ok (node ~at:s ty (Field (r, f, false, fpath)))
  (* the quantifier sugar of a written refinement, by shape as in [Pred]: the
     element under a fresh binder, run as [quant_app] *)
  | List (Paren, { node = Atom (Ident, ("forall" | "exists" | "sum" as q)); _ } :: args) when Pred.quant_shape args <> None -> (
      let x, l, b = Option.get (Pred.quant_shape args) in
      let* l = exec c vars l in
      match Ty.repr l.ty with
      | TCon ({ modpath = []; name = "list" }, [ elt ]) -> (
          let n = fresh c "rc_q" in
          let* body = exec c ((x, var ~at:s n elt) :: vars) b in
          let lam = node ~at:s (Ty.arrows [ elt ] body.ty) (Lambda ([ (n, elt) ], body)) in
          let res = if q = "sum" then Ty.int_ else Ty.bool_ in
          let f = var ~at:s ("%" ^ q) (Ty.arrows [ lam.ty; l.ty ] res) in
          match quant_app c f [ lam; l ] with Some d -> Ok (node ~at:s res d) | None -> other "`%s` is outside the predicate grammar" q)
      | _ -> other "the list of `%s` is not a list" q)
  | List (Paren, { node = Atom (Ident, h); _ } :: args) -> (
      let* args = List.fold_right (fun a acc -> let* a = exec c vars a in let* acc = acc in Ok (a :: acc)) args (Ok []) in
      let tys = List.map (fun (a : expr) -> a.ty) args in
      let app ?(path = []) ?(pure = true) res =
        Ok (node ~at:s res (App (var ~at:s ~path ~pure h (Ty.arrows tys res), args)))
      in
      let prim_or_measure () =
        if List.mem_assoc h vars then other "`%s` is shadowed by a parameter of the same name" h
        else
          match List.assoc_opt h c.sc.ms with
          | Some ret -> (
              match args with
              | [ _ ] -> app ~pure:false ret
              | _ -> other "measure `%s` takes one argument" h)
          | None when List.mem h c.sc.abstract -> Error (Abstract h)
          | None -> (
              match List.assoc_opt h c.sc.preds with
              | Some (params, _) when List.compare_lengths params args = 0 -> Ok (expand c (node ~at:s Ty.bool_ (Lit LUnit)) h args)
              | _ -> other "`%s` is not a measure, a pred or a constant in scope" h)
      in
      match (h, args) with
      | ("and" | "or"), _ :: _ :: _ | "not", [ _ ] | "=>", [ _; _ ] -> app Ty.bool_
      | "<=>", [ _; _ ] -> Ok (node ~at:s Ty.bool_ (App (var ~at:s "=" (Ty.arrows tys Ty.bool_), args)))
      | op, [ _; _ ] when List.mem op comparison -> app Ty.bool_
      (* Known gap: the logic's [+ - *] are ℤ ([mul] for a product of two
         non-literals), but at run time they are OCaml's wrapping operators, so a runtime check of a
         product can pass where the ℤ reading fails. Static proofs are unaffected. *)
      | ("+" | "-" | "*"), [ _; _ ] | "neg", [ _ ] -> app Ty.int_
      | ("Int.max" | "Int.min"), [ _; _ ] | "Int.abs", [ _ ] -> app ~path:[ "Int" ] Ty.int_
      | "/", [ a; b ] -> Ok (node ~at:s Ty.int_ (Div (a, b)))
      | "mod", [ a; b ] -> Ok (node ~at:s Ty.int_ (Rem (a, b)))
      | "if", [ k; a; b ] -> Ok (node ~at:s a.ty (If (k, a, b)))
      | "in_range", [ e ] ->
          let lo, hi = (match ints [ min_int; max_int ] with [ a; b ] -> (a, b) | _ -> assert false) in
          let le a b = node ~at:s Ty.bool_ (App (var ~at:s "<=" (Ty.arrows [ Ty.int_; Ty.int_ ] Ty.bool_), [ a; b ])) in
          Ok (node ~at:s Ty.bool_ (App (var ~at:s "and" (Ty.arrows [ Ty.bool_; Ty.bool_ ] Ty.bool_), [ le lo e; le e hi ])))
      | _, [ (a : expr) ] when transparent h <> None && not (List.mem_assoc h c.sc.ms) ->
          let path, ml, pure = Option.get (transparent ~arg:a.ty h) in
          Ok (node ~at:s Ty.int_ (App (var ~at:s ~path ~pure ml (Ty.arrows tys Ty.int_), args)))
      | _ -> prim_or_measure ())
  | _ -> other "`%s` is outside the predicate grammar" (Sexp.to_string s)

let skip c ~site:(span, path) (p : Sexp.t) why =
  let p = Sexp.to_string p in
  let msg =
    match why with
    | Abstract m -> Printf.sprintf "predicate over an abstract measure `%s` has no executable form; `%s` is not checked at run time" m p
    | Other w -> Printf.sprintf "%s, so `%s` is not checked at run time" w p
  in
  c.skips :=
    Diag.make ~code:"refine/runtime-check-skipped" ~span ~path
      ~fixes:[ { Diag.title = "state the check as an assert, or give the measure a body"; applicability = Hint; kind = None; cls = Local; edits = [] } ]
      msg
    :: !(c.skips)

(* The check [FILE:L:C: kind pred] of refinement predicate [p] at [pos]; [None] (and a warning at
   [site]) when [p] cannot run. The label is the whole abort text: emission does not prefix it. *)
let boundary c ~(pos : Loc.span) ~kind ~site ~vars (p : Sexp.t) : (string * expr) option =
  match exec c vars p with
  | Ok pe -> Some (Printf.sprintf "%s:%d:%d: %s %s" pos.file pos.start.line pos.start.col kind (Sexp.to_string p), pe)
  | Error why -> skip c ~site p why; None

(* ---------- contracts and refined signatures ---------- *)

(* The abort text of a check of the written predicate [p]: [FILE:L:C: kind p], at [p]'s own span. *)
let label ~kind (p : Sexp.t) =
  Printf.sprintf "%s:%d:%d: %s %s" p.span.file p.span.start.line p.span.start.col kind (Sexp.to_string p)

(* [f]'s contracts as [(kind, label, p)]: the label of 11 §3 from the written (requires p)/(ensures p)
   attribute ([f.contracts] keeps the attribute order, one entry per attribute that typed). *)
let labelled_contracts (f : fn) =
  let srcs = List.filter_map (function Ast.Requires s -> Some ("requires", s) | Ast.Ensures s -> Some ("ensures", s) | _ -> None) f.attrs in
  if List.compare_lengths srcs f.contracts = 0 && List.for_all2 (fun (k, _) (l, _) -> k = l) srcs f.contracts then
    List.map2 (fun (k, s) (_, p) -> (k, label ~kind:k s, p)) srcs f.contracts
  else
    (* unreachable: Infer types every (requires p)/(ensures p) attribute into [f.contracts], in
       attribute order, so the two lists always agree; kept as a total fallback (the label
       [f: kind]) rather than an exception *)
    List.map (fun (k, p) -> (k, f.name ^ ": " ^ k, p)) f.contracts

(* [pre]/[post]: the refined-signature checks of 06 §8, around the fn's own [requires]/[ensures]
   contracts; every label is the whole abort text (emission does not prefix it). *)
let wrap ?(pre = []) ?(post = []) ~(contracts : (string * string * expr) list) ~ret (body : expr) : expr =
  let mk ?(ty = body.ty) e : expr = { e; ty; loc = body.loc; path = body.path } in
  let labelled k = List.filter_map (fun (k', l, p) -> if k' = k then Some (l, p) else None) contracts in
  let body =
    match post @ labelled "ensures" with
    | [] -> body
    | checks ->
        let var = mk ~ty:ret (Var { ml = "result"; path = []; pure = true; def = None; nli = None; lemma = false }) in
        let chain = List.fold_right (fun (l, p) k -> mk (RuntimeCheck (l, p, k))) checks var in
        mk (Let ([ (PVar "result", body) ], chain))
  in
  List.fold_right (fun (l, p) k -> mk (RuntimeCheck (l, p, k))) (pre @ labelled "requires") body

let contracts (f : fn) = wrap ~contracts:(labelled_contracts f) ~ret:f.ret f.body

(* ---------- refinement aliases ---------- *)

let entry mp (d : Ast.tydecl) = (mp, d.tparams, match d.tdef with Ast.Alias b -> Some b | _ -> None)

(* [seeds]: the refined aliases of the prelude and the imports (module path, declaration), which an
   [(open M)] makes answer to their unqualified names, with Vc.walk's precedence: the latest open
   wins over an earlier open's seed, a type this module declares is never displaced, and a later
   declaration replaces the seed *)
let rec aliases_of ~seeds tbl mp (ts : top list) =
  List.iter
    (function
      | TType ds -> List.iter (fun (d : Ast.tydecl) -> Hashtbl.replace tbl (mp @ [ d.tname.name ]) (entry mp d)) ds
      | TOpen (opened, _) ->
          List.iter
            (fun (amp, (d : Ast.tydecl)) ->
              let key = mp @ [ d.tname.name ] in
              match Hashtbl.find_opt tbl key with
              | Some (emp, _, _) when emp = mp -> ()
              | _ -> if amp = opened then Hashtbl.replace tbl key (entry amp d))
            seeds
      | TModule { name; body; _ } | TFunctor { name; body; _ } -> aliases_of ~seeds tbl (mp @ [ name ]) body
      | _ -> ())
    ts

let find_alias c mp path n =
  let rec go k =
    if k < 0 then None
    else match Hashtbl.find_opt c.aliases (List.filteri (fun i _ -> i < k) mp @ path @ [ n ]) with Some d -> Some d | None -> go (k - 1)
  in
  go (List.length mp)

let rec subst_ast sub (t : Ast.ty) : Ast.ty =
  let s = subst_ast sub in
  match t with
  | TVar n -> ( match List.assoc_opt n sub with Some x -> x | None -> t)
  | TName (p, n, a) -> TName (p, n, List.map s a)
  | TTuple ts -> TTuple (List.map s ts)
  | TArrow (a, r) -> TArrow (List.map (fun (n, t) -> (n, s t)) a, s r)
  | TRefine (v, b, p) -> TRefine (v, s b, p)
  | TResult (t, RowType e) -> TResult (s t, RowType (s e))
  | TResult (t, Row r) -> TResult (s t, Row (List.map (fun (c, ts) -> (c, List.map s ts)) r))
  | TSendable t -> TSendable (s t)

(* The top-level refinements of a written type, aliases expanded: (binder, predicate, written
   inline here?) — an alias's predicate names only its own binder. *)
let rec refinements c ~mp ?(inline = true) depth (t : Ast.ty) : (string * Sexp.t * bool) list =
  if depth > 32 then []
  else
    match t with
    | TRefine (v, b, p) -> refinements c ~mp ~inline (depth + 1) b @ [ (v, p, inline) ]
    | TVar n | TName (_, n, _) -> (
        let path, args = match t with TName (p, _, a) -> (p, a) | _ -> ([], []) in
        match find_alias c mp path n with
        | Some (tmp, tparams, Some body) ->
            let body = if List.length tparams = List.length args then subst_ast (List.combine tparams args) body else body in
            refinements c ~mp:tmp ~inline:false (depth + 1) body
        | _ -> [])
    | _ -> []

(* The checks of the refinements written on [f]'s parameters and result (06 §8): [(pre, post)]. A
   parameter's binder denotes the parameter, a result's the local [result]. *)
let signature_checks c (f : fn) =
  if List.compare_lengths f.params f.rparams <> 0 then ([], [])
  else
    let at = f.body in
    let pvar (n, ty) : string * expr = (n, { e = Var { ml = n; path = []; pure = false; def = None; nli = None; lemma = false }; ty; loc = at.loc; path = at.path }) in
    let pvars = List.map pvar f.params in
    let check kind vars (p : Sexp.t) =
      boundary c ~pos:p.span ~kind ~site:(p.span, p.path) ~vars p
    in
    (* an optional without a default binds an option and its written refinement is on the payload:
       checked as [match n with Some v -> p v | None -> true] *)
    let opt_only = List.map (function POptional (_, None) -> true | _ -> false) (if List.compare_lengths f.labels f.params = 0 then f.labels else List.map (fun _ -> PNone) f.params) in
    let pre =
      List.concat
        (List.map2
           (fun ((pv : string * expr), opt) rp ->
             let pn, pe = pv in
             match (opt, Ty.repr pe.ty) with
             | true, Ty.TCon ({ modpath = []; name = "option" }, [ pt ]) ->
                 let v = fresh c "rc_some" in
                 let mk ?(ty = Ty.bool_) d : expr = { e = d; ty; loc = at.loc; path = at.path } in
                 let ve = mk ~ty:pt (Var { ml = v; path = []; pure = false; def = None; nli = None; lemma = false }) in
                 List.filter_map
                   (fun (b, p, inline) ->
                     Option.map
                       (fun (l, chk) ->
                         let cl pat body = { pat; guard = None; body; remaining_row = None; split_or = false } in
                         ( l,
                           mk (Match (snd pv, [ cl (PCtor ("Some", [ PVar v ], false, [], None)) chk; cl (PCtor ("None", [], false, [], None)) (mk (Lit (LBool true))) ])) ))
                       (check "requires" ((b, ve) :: (if inline then List.filter (fun (n, _) -> n <> pn) pvars else [])) p))
                   (refinements c ~mp:c.mp 0 rp)
             | _ -> List.filter_map (fun (v, p, inline) -> check "requires" ((v, pe) :: (if inline then pvars else [])) p) (refinements c ~mp:c.mp 0 rp))
           (List.combine pvars opt_only) f.rparams)
    in
    let post =
      let r = { e = Var { ml = "result"; path = []; pure = true; def = None; nli = None; lemma = false }; ty = f.ret; loc = at.loc; path = at.path } in
      List.filter_map (fun (v, p, inline) -> check "ensures" ((v, r) :: (if inline then pvars else [])) p) (refinements c ~mp:c.mp 0 f.rret)
    in
    (pre, post)

(* ---------- refined calls (a .nli boundary, 06 §8, 11 §6) ---------- *)

(* The pieces of [call]: the arguments as bound ([named]: the binder, the value the call reads, the
   bound expression), the precondition checks and the call with its result check. [~prefix]: the
   call may consume a prefix of the boundary's parameters (the body of a compiler eta lambda over
   labelled parameters); only the supplied parameters are checked then, and the result check needs
   them all. *)
let call_parts c ~prefix (e : expr) (f : expr) (args : expr list) =
  match f.e with
  | Var { ml; def = None; _ } when String.contains ml '.' -> (
      match Boundary.lookup c.bounds ml with
      | Some b when (let k = List.compare_lengths b.params args in k = 0 || (prefix && k > 0)) ->
          let full = List.compare_lengths b.params args = 0 in
          let nargs = List.length args in
          let optional0 = if List.compare_lengths b.optional b.params = 0 then b.optional else List.map (fun _ -> false) b.params in
          let b = { b with params = List.filteri (fun i _ -> i < nargs) b.params } in
          let optional0 = List.filteri (fun i _ -> i < nargs) optional0 in
          let mk ?(ty = e.ty) d : expr = { e = d; ty; loc = e.loc; path = e.path } in
          let atomic (a : expr) = match a.e with Var _ | Lit _ | Omit -> true | _ -> false in
          let var_of (a : expr) = let n = fresh c "rc_arg" in (Some n, mk ~ty:a.ty (Var { ml = n; path = []; pure = false; def = None; nli = None; lemma = false })) in
          (* an [Omit] stays as it is (it is no value) and [Some e] keeps its constructor, so the call
             prints [~x:] and not [?x:]; only [e] is bound *)
          let named =
            List.map
              (fun (a : expr) ->
                if atomic a then (None, a, a)
                else
                  match a.e with
                  | Ctor ({ ml = "Some"; path = []; args = [ p ]; _ } as k) when not (atomic p) ->
                      let n, v = var_of p in
                      (n, { a with e = Ctor { k with args = [ v ] } }, p)
                  | _ -> let n, v = var_of a in (n, v, a))
              args
          in
          let vals = List.map (fun (_, v, _) -> v) named in
          let by_name = List.concat (List.map2 (fun (n, _) v -> match n with Some n -> [ (n, v) ] | None -> []) b.params vals) in
          let site = (e.loc, e.path) in
          let optional = optional0 in
          (* the top-level refinements of a component, through the aliases it names (an alias such as
             [Dd.half : (-> cents cents)] is checked as its inline spelling); an unqualified
             alias name resolves in the .nli's own module [b.bmp]. A predicate from an alias body
             names only its own binder; an inline one may name the other arguments *)
          let refs t = refinements c ~mp:b.bmp 0 t in
          let vars_of bv x inline = (bv, x) :: (if inline then by_name else []) in
          let pre =
            List.concat
              (List.map2
                 (fun ((_, rp), opt) (v : expr) ->
                   match (opt, Ty.repr v.ty) with
                   | _ when (match v.e with Omit -> true | _ -> false) -> []
                   | true, Ty.TCon ({ modpath = []; name = "option" }, [ pt ]) ->
                       (* the option's payload, when there is one *)
                       let x = fresh c "rc_some" in
                       let xe = mk ~ty:pt (Var { ml = x; path = []; pure = false; def = None; nli = None; lemma = false }) in
                       let cl pat body = { pat; guard = None; body; remaining_row = None; split_or = false } in
                       List.filter_map
                         (fun (bv, p, inline) ->
                           Option.map
                             (fun (l, chk) ->
                               (l, mk ~ty:Ty.bool_ (Match (v, [ cl (PCtor ("Some", [ PVar x ], false, [], None)) chk; cl (PCtor ("None", [], false, [], None)) (mk ~ty:Ty.bool_ (Lit (LBool true))) ]))))
                             (boundary c ~pos:e.loc ~kind:"requires" ~site ~vars:(vars_of bv xe inline) p))
                         (refs rp)
                   | true, _ -> []
                   | false, _ -> List.filter_map (fun (bv, p, inline) -> boundary c ~pos:e.loc ~kind:"requires" ~site ~vars:(vars_of bv v inline) p) (refs rp))
                 (List.combine b.params optional) vals)
          in
          let inner = mk (App (f, vals)) in
          let inner =
            match refs b.ret with
            | _ :: _ as rs when full -> (
                let r = fresh c "rc_res" in
                let rv = mk (Var { ml = r; path = []; pure = false; def = None; nli = None; lemma = false }) in
                match List.filter_map (fun (bv, p, inline) -> boundary c ~pos:e.loc ~kind:"ensures" ~site ~vars:(vars_of bv rv inline) p) rs with
                | [] -> inner
                | chks -> mk (Let ([ (PVar r, inner) ], List.fold_right (fun (l, pe) k -> mk (RuntimeCheck (l, pe, k))) chks rv)))
            | _ -> inner
          in
          Some (named, pre, inner)
      | _ -> None)
  | _ -> None

(* the checks [pre] before [k], then the bindings of [named] around them *)
let assemble (e : expr) named pre (k : expr) : expr =
  let mk d : expr = { e = d; ty = k.ty; loc = e.loc; path = e.path } in
  let checked = List.fold_right (fun (l, p) k -> mk (RuntimeCheck (l, p, k))) pre k in
  List.fold_right
    (fun (n, _, (a : expr)) k -> match n with Some n -> mk (Let ([ (PVar n, a) ], k)) | None -> k)
    named checked

(* [(f a1 .. an)] with [f] a boundary of [Boundary]: the arguments are bound once, each refinement
   is checked before the call (a result refinement after it), at the call's own position. The callee
   is the interop item Infer bound, by its OCaml name, however it is written: [(M.f x)], or [(f x)]
   under [(open M)] (a local's or a user value's [ml] is never an interop name: no dot, or a [def]). *)
let call c (e : expr) (f : expr) (args : expr list) : expr option =
  Option.map (fun (named, pre, inner) -> assemble e named pre inner) (call_parts c ~prefix:false e f args)

(* A compiler eta lambda whose body is a boundary call: the checks of the
   supplied arguments that name no lambda parameter are hoisted before the lambda, so its body stays
   the bare call the emitter contracts into the partial application (a check inside the lambda would
   leave [fun ~x ?o -> check; M.f ~x ?o ~y:1], OCaml's warning 16). Infer bound every non-atomic
   supplied argument before the lambda, so a hoisted check reads the same values the call does; it
   runs when the partial application is evaluated, before any full application, so a full
   application with a failing argument never happens. Checks that name a lambda parameter, and the
   result check, stay inside (the emitter silences warning 16 on such a lambda). *)
let eta_call c (e : expr) ps (b : expr) (f : expr) (args : expr list) : expr_desc =
  match call_parts c ~prefix:true b f args with
  | None -> Lambda (ps, { b with e = App (f, args) })
  | Some (named, pre, inner) ->
      if List.exists (fun (n, _, _) -> n <> None) named then Lambda (ps, assemble b named pre inner)
      else
        let mentions (p : expr) = let ns = Anf.names p in List.exists (fun (n, _) -> Hashtbl.mem ns n) ps in
        let inside, out = List.partition (fun (_, p) -> mentions p) pre in
        let lam = { e with e = Lambda (ps, assemble b [] inside inner) } in
        (assemble e [] out lam).e

let rec pat_vars : pat -> string list = function
  | PWild | PLit _ -> []
  | PVar x -> [ x ]
  | PCtor (_, ps, _, _, _) | PList ps | PTuple ps | POr ps -> List.concat_map pat_vars ps
  | PCons (a, b) -> pat_vars a @ pat_vars b
  | PRecord (fs, _) -> List.map (fun (_, v, _) -> v) fs
  | PAs (p, x) -> pat_vars p @ [ x ]

let rec expr c (e : expr) : expr =
  let under xs = expr { c with bound = xs @ c.bound } in
  let expr = expr c in
  let d : expr_desc =
    match e.e with
    | Assert (p, src) -> RuntimeCheck (label ~kind:"assert" src, pred c p, { e = Lit LUnit; ty = Ty.unit_; loc = e.loc; path = e.path })
    | Assume _ -> Lit LUnit
    | (Lit _ | Var _ | Todo _ | Unreachable | Omit) as d -> d
    | Ctor k -> Ctor { k with args = List.map expr k.args }
    (* the quantifier sugar: [quant_app] *)
    | App (({ e = Var { ml = "%forall" | "%exists"; _ }; _ } as f), xs) | App (({ e = Var { ml = "%sum"; _ }; _ } as f), ([ _; _ ] as xs)) ->
        Option.get (quant_app c f (List.map expr xs))
    (* a pred applied in a contract or assert runs inlined, as in a refinement:
       a pred has no OCaml definition. Infer reads a name as a pred only inside a predicate and only
       when no value has it, so program code, a top-level value ([def]) and a local binder never inline *)
    | App ({ e = Var { ml; path = []; def = None; _ }; _ }, args) when c.in_pred && List.mem_assoc ml c.sc.preds && not (List.mem ml c.bound) ->
        (expand c e ml (List.map expr args)).e
    | App (x, xs) -> (
        let x = expr x and xs = List.map expr xs in
        match call c e x xs with Some r -> r.e | None -> App (x, xs))
    | List xs -> List (List.map expr xs)
    | Tuple xs -> Tuple (List.map expr xs)
    | Do xs -> Do (List.map expr xs)
    | Record (fs, p) -> Record (List.map (fun (n, x) -> (n, expr x)) fs, p)
    | Update (x, fs, p) -> Update (expr x, List.map (fun (n, y) -> (n, expr y)) fs, p)
    | Field (x, n, m, p) -> Field (expr x, n, m, p)
    | Deref x -> Deref (expr x)
    | Ref x -> Ref (expr x)
    | Coerce (x, r) -> Coerce (expr x, r)
    | RuntimeCheck (l, p, k) -> RuntimeCheck (l, expr p, expr k)
    | Lambda (ps, ({ e = App (x, xs); _ } as b)) when Tast.is_eta_lambda ps && not c.in_pred ->
        let go = under (List.map fst ps) in
        eta_call c e ps b (go x) (List.map go xs)
    | Lambda (ps, b) -> Lambda (ps, under (List.map fst ps) b)
    | Let (bs, b) ->
        (* sequential, as the emitted lets: each right-hand side sees the binders before it *)
        let rec go acc = function
          | [] -> ([], acc)
          | (p, x) :: rest ->
              let x = under acc x in
              let rest, acc = go (pat_vars p @ acc) rest in
              ((p, x) :: rest, acc)
        in
        let bs, acc = go [] bs in
        Let (bs, under acc b)
    | LetQ q ->
        let vs = List.concat_map (fun (p, _, _) -> pat_vars p) q.binds in
        LetQ { q with binds = List.map (fun (p, x, r) -> (p, under vs x, r)) q.binds; body = under vs q.body }
    | Letrec (fs, b) ->
        let ns = List.map (fun (n, _, _, _) -> n) fs in
        Letrec (List.map (fun (n, ps, ls, x) -> (n, ps, ls, under (List.map fst ps @ ns) x)) fs, under ns b)
    | If (a, b, k) -> If (expr a, expr b, expr k)
    | Match (s, cls) ->
        Match
          ( expr s,
            List.map
              (fun (cl : clause) ->
                let vs = pat_vars cl.pat in
                { cl with guard = Option.map (under vs) cl.guard; body = under vs cl.body })
              cls )
    | Set (a, b) -> Set (expr a, expr b)
    | SetField (a, f, b, p) -> SetField (expr a, f, expr b, p)
    | Div (a, b) -> Div (expr a, expr b)
    | Rem (a, b) -> Rem (expr a, expr b)
    | Parallel { pool; binds; body } ->
        Parallel { pool = expr pool; binds = List.map (fun (n, x) -> (n, expr x)) binds; body = under (List.map fst binds) body }
    | Unsafe (x, r) -> Unsafe (expr x, r)
  in
  { e with e = d }

(* a predicate: a contract or an assert's condition *)
and pred c (p : expr) : expr = expr { c with in_pred = true } p

let fn c (f : fn) =
  let pre, post = signature_checks c f in
  let c = { c with bound = List.map fst f.params @ c.bound } in
  let f = { f with body = expr c f.body; contracts = List.map (fun (l, p) -> (l, pred c p)) f.contracts } in
  { f with body = wrap ~pre ~post ~contracts:(labelled_contracts f) ~ret:f.ret f.body; contracts = [] }  (* the contracts now live in the body *)

(* What a top-level list lets a predicate name: its own measures, preds and constants by name, a
   nested module's by qualified name, except the measures the module's sig leaves abstract. *)
let rec scope_of (ts : top list) : scope =
  List.fold_left
    (fun sc t ->
      match t with
      | TMeasure (f : fn) -> { sc with ms = (f.name, f.ret) :: sc.ms }
      | TPred { name; params; body } -> { sc with preds = (name, (params, body)) :: sc.preds }
      | TVal { name; ty; body = { e = Lit (LInt n); _ }; _ } when Ty.equal ty Ty.int_ -> { sc with consts = (name, n) :: sc.consts }
      | TOpen (p, _) ->
          (* what an open brings into scope reads unqualified, as OCaml's [open M] makes it *)
          let pre = String.concat "." p ^ "." in
          let strip (n, x) = if String.starts_with ~prefix:pre n then Some (String.sub n (String.length pre) (String.length n - String.length pre), x) else None in
          { sc with
            ms = List.filter_map strip sc.ms @ sc.ms;
            abstract = List.filter_map (fun n -> Option.map fst (strip (n, ()))) sc.abstract @ sc.abstract;
            consts = List.filter_map strip sc.consts @ sc.consts }
      | TModule { name; sg; body; _ } | TFunctor { name; sg; body; _ } ->
          let inner = scope_of body in
          (* a measure a sig declares is a val to clients (06 §7.5): with a body in the module it runs;
             only one with no implementation has no executable form *)
          let hidden = List.concat_map (function SigMeasure (n, _, _, _) -> [ n ] | _ -> []) (Option.value sg ~default:[]) in
          let bodiless = List.filter (fun n -> not (List.mem_assoc n inner.ms)) hidden in
          let q n = name ^ "." ^ n in
          { sc with
            ms = List.map (fun (n, t) -> (q n, t)) inner.ms @ sc.ms;
            abstract = List.map q bodiless @ List.map q inner.abstract @ sc.abstract;
            consts = List.map (fun (n, v) -> (q n, v)) inner.consts @ sc.consts }
      | _ -> sc)
    { ms = []; abstract = []; consts = []; preds = [] } ts

let join inner outer =
  { ms = inner.ms @ outer.ms; abstract = inner.abstract @ outer.abstract; consts = inner.consts @ outer.consts;
    preds = inner.preds @ outer.preds }

let rec top c (t : top) : top =
  match t with
  | TFn fs -> TFn (List.map (fn c) fs)
  | TVal v -> TVal { v with body = expr c v.body }
  | TTest (n, b) -> TTest (n, expr c b)
  | TTestIo (n, b) -> TTestIo (n, expr c b)
  | TMeasure f -> TMeasure (fn c f)
  | (TPred _ | TQualifier _ | TInvariant _) as t -> t
  | TProperty p -> TProperty { p with binds = List.map (fun (x, g) -> (x, expr c g)) p.binds; body = expr c p.body }
  | TModule m -> TModule { m with body = tops { c with mp = c.mp @ [ m.name ] } m.body }
  | TFunctor m -> TFunctor { m with body = tops { c with mp = c.mp @ [ m.name ] } m.body }
  | (TType _ | TModuleApp _ | TSig _ | TOpen _) as t -> t

and tops c ts =
  let c = { c with sc = join (scope_of ts) c.sc } in
  List.map (top c) ts

let run (f : file) =
  let aliases = Hashtbl.create 8 in
  let seeds = Env.prelude_aliases () @ f.nli_aliases in
  aliases_of ~seeds aliases [] f.tops;
  (* as in Vc.make: after the file's own types, every type a
     prelude or imported .nli declares answers to its qualified key with the .nli's declaration (a
     refined alias's body, else no refinement), so a same-named user module ([(module Decimal (type
     cents int))]) never displaces it and a .nli name never falls back to a user type *)
  List.iter
    (fun k -> Hashtbl.replace aliases k (List.filteri (fun i _ -> i < List.length k - 1) k, [], None))
    (Env.prelude_type_keys ()
    @ List.concat_map (fun (i : import) -> Env.nli_type_keys ~modpath:(String.split_on_char '.' i.imodule) i.iitems) f.imports);
  List.iter (fun (mp, (d : Ast.tydecl)) -> Hashtbl.replace aliases (mp @ [ d.tname.name ]) (entry mp d)) seeds;
  let c = { sc = scope_of []; tydefs = Tydefs.make f; skips = ref []; counter = ref 0; bounds = Boundary.checks f; aliases; mp = []; in_pred = false; bound = [] } in
  let tops = tops c f.tops in
  ({ f with tops }, List.rev !(c.skips))

let file f = fst (run f)
let skipped f = snd (run f)
