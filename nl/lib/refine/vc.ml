(* Constraint generation (spec 06 §4.4-§7). See the .mli. *)
open Logic

type source = Declared | Inferred | Callee of string

type binder = {
  name : string;
  shown : string;
  ty : string;
  sort : sort;
  refinement : prop;
  source : source;
  span : Loc.span option;
  user : bool;
}

type ctor_fact = { cf_v : term; cf_ctor : string; cf_sort : sort; cf_args : term list }

type obligation = {
  origin : string;
  span : Loc.span;
  path : int list;
  hyps : prop list;
  goal : prop;
  code : string;
  env_excerpt : binder list;
  decls : decls;
  expected : string option;
  actual : string option;
  abinder : binder option;
  budget : int option;
  defs : (string * term) list;
  srcs : (string * Loc.span) list;
  names : (string * string) list;
  site : Loc.span * int list;
  cfacts : ctor_fact list;
}

type template = { tprop : prop; tvars : (string * sort) list; tvalue : string option }

type kclause = { chyps : prop list; chead : term list option; cfacts : ctor_fact list }

type kconstraint = {
  kvar : string;
  kbinder : string;
  ksort : sort;
  kformals : (string * sort) list;
  khyps : prop list;
  ksite : Loc.span * int list;
  kscope : (string * sort) list;
  kmeasures : (string * sort) list;
  ktemplates : template list;
  kclauses : kclause list;
  kdecls : decls;
}

(* [nl type --node]: see vc.mli. *)
type probe = {
  ptarget : int list;
  mutable phit : binder option;
  mutable pks : kconstraint list option;
  mutable pdefs : (string * term) list;
  mutable psrcs : (string * Loc.span) list;
  mutable pnames : (string * string) list;
}

let probe : probe option ref = ref None

let probe_hit path b = match !probe with Some p when p.phit = None && p.ptarget = path -> p.phit <- Some b | _ -> ()

(* The end of a function's walk: the κs of the function the probe was hit in. *)
let probe_done ?(names = []) ks ~defs ~srcs =
  match !probe with
  | Some p when p.phit <> None && p.pks = None ->
      p.pks <- Some ks;
      p.pdefs <- defs;
      p.psrcs <- srcs;
      p.pnames <- names
  | _ -> ()

(* A κ application [(κi v a1 ..)] is a pseudo-measure [%κi]: nl identifiers never contain [%], and
   no other [%]-named measure (a generated quantifier measure [%forall_N]) starts with [%κ]. *)
let kapp kvar args = Holds (Measure ("%" ^ kvar, Bool, args))
let kapp_view = function
  | Holds (Measure (m, Bool, args)) when String.starts_with ~prefix:"%\xce\xba" m && not (String.contains m '.') -> Some (String.sub m 1 (String.length m - 1), args)
  | _ -> None

let show = to_surface
let actual_text b = if b.refinement = True then b.ty else Printf.sprintf "{%s : %s | %s}" b.name b.ty (show b.refinement)

(* ---------- surface helpers ---------- *)

let sx node = { Sexp.node; span = Loc.dummy; path = []; mark = None; origin = None }
let atom k s = sx (Sexp.Atom (k, s))
let slist xs = sx (Sexp.List (Paren, xs))
let ident s = atom Sexp.Ident s

(* A variable as written: a prelude value's [ml] is already its dotted path ([List.length]). *)
let written ml path = if path = [] || String.contains ml '.' then ml else String.concat "." (path @ [ ml ])
let base c = match String.rindex_opt c '.' with Some i -> String.sub c (i + 1) (String.length c - i - 1) | None -> c
let conj = function [] -> True | [ p ] -> p | ps -> And ps
let sort_of (t : Ty.t) = sort_of_ty t
let rec is_prefix a b = match (a, b) with [], _ -> true | x :: a, y :: b -> x = y && is_prefix a b | _ :: _, [] -> false

(* ---------- signatures ---------- *)

type sigt = {
  sname : string;  (* as written at the call (set per call) *)
  smp : string list;  (* the module the signature is written in *)
  sparams : (string option * Ast.ty) list;
      (* each parameter's name as written ([~x], [?x], [x]: {!Ast.lbl_of_name}; a binder by
         {!Ast.arg_name}) and its written type; an optional's is its payload's *)
  sdefaults : (string * Tast.expr) list;
      (* the defaulted optionals of an in-file fn, by binder name, with their default atoms; [] through a sealing signature or a .nli *)
  sret : Ast.ty;
  srequires : Sexp.t list;
  sensures : Sexp.t list;
  sdecreases : Sexp.t option;
  squal : string list;  (* the item's qualified path ([] for a prelude item or a local) *)
}

(* a written arrow's arguments as refinement binders: [(~x : T)] and [(?x : T)] name [x] *)
let unlabel ps = List.map (fun (n, t) -> (Ast.arg_name n, t)) ps

(* A parameter's type as the VC sees its value: an optional parameter without a default is the option the
   body binds, [(option T)], refinements on the payload; any other is its written type (a defaulted
   optional's value is the payload or the default). *)
let vc_param (sg_defaults : (string * Tast.expr) list) ((pn, w) : string option * Ast.ty) : Ast.ty =
  match Ast.lbl_of_name pn with
  | Optional x when not (List.mem_assoc x sg_defaults) -> Ast.TName ([], "option", [ w ])
  | _ -> w

(* Its program type, from the callee's arrow component (the payload [T] for an optional). *)
let vc_param_ty (sg_defaults : (string * Tast.expr) list) (pn : string option) (t : Ty.t) : Ty.t =
  match Ast.lbl_of_name pn with Optional x when not (List.mem_assoc x sg_defaults) -> Ty.option_ t | _ -> t

(* The refined interop items: their .nli signatures ({!Boundary.refined}: the prelude's, then the file's
   imports'), by the OCaml name their uses carry ([Nl_rt.String.to_list] for a shimmed item); named as
   written in nl ([String.to_list]). *)
let nli_sigs (file : Tast.file) =
  List.filter_map
    (fun (r : Env.refined) ->
      match r.rty with
      | Ast.TArrow (ps, ret) ->
          Some (r.rml, { sname = r.rname; smp = r.rmp; sparams = ps; sdefaults = []; sret = ret; srequires = []; sensures = []; sdecreases = None; squal = [] })
      | _ -> None)
    (Boundary.refined file @ Env.poly_prelude ())

let contracts (attrs : Ast.attr list) =
  ( List.filter_map (function Ast.Requires s -> Some s | _ -> None) attrs,
    List.filter_map (function Ast.Ensures s -> Some s | _ -> None) attrs,
    List.find_map (function Ast.Decreases s -> Some s | _ -> None) attrs )

let sig_of mp (f : Tast.fn) =
  let srequires, sensures, sdecreases = contracts f.attrs in
  (* the binder keeps its label mark ([~n], [?n]), as a written arrow does *)
  let written (n, _) l = match (l : Tast.plabel) with PNone -> Some n | PLabelled _ -> Some ("~" ^ n) | POptional _ -> Some ("?" ^ n) in
  let labels = if List.length f.labels = List.length f.params then f.labels else List.map (fun _ -> Tast.PNone) f.params in
  let sparams =
    if List.length f.params = List.length f.rparams then List.map2 (fun (p, l) t -> (written p l, t)) (List.combine f.params labels) f.rparams
    else List.map2 (fun p l -> (written p l, Ast.TVar "_")) f.params labels
  in
  (* one key: the parameter's name in [sparams], [Ast.arg_name] of its written
     [?n] (the binder, which a refinement names; a macro-introduced binder [n__1] keeps its
     mark there too), which every lookup reads ([vc_param], [vc_param_ty], [call], the definition) *)
  let sdefaults =
    List.concat
      (List.map2 (fun p l -> match ((l : Tast.plabel), Option.bind (written p l) (fun w -> Ast.arg_name (Some w))) with POptional (_, Some d), Some k -> [ (k, d) ] | _ -> []) f.params labels)
  in
  { sname = f.name; smp = mp; sparams; sdefaults; sret = f.rret; srequires; sensures; sdecreases; squal = mp @ [ f.name ] }

(* ---------- the file ---------- *)

type tdecl = { tmp : string list; decl : Ast.tydecl }

(* A signature invariant (06 §7.5) of module [imod] on the values of sort [isort]. *)
type inv = {
  imod : string list;
  isort : sort;
  ibinder : string;
  ipred : Sexp.t;
  ishown : string;
  itext : string;  (* the predicate as written *)
  iwty : Ast.ty;  (* the binder's type as written, refinements stripped *)
  ik : int;  (* its index in [ctx.invs] *)
}

(* A written type without its refinements. *)
let rec strip (t : Ast.ty) : Ast.ty =
  match t with
  | TRefine (_, b, _) -> strip b
  | TVar _ -> t
  | TName (p, n, a) -> TName (p, n, List.map strip a)
  | TTuple ts -> TTuple (List.map strip ts)
  | TArrow (a, r) -> TArrow (List.map (fun (n, t) -> (n, strip t)) a, strip r)
  | TResult (t, RowType e) -> TResult (strip t, RowType (strip e))
  | TResult (t, Row r) -> TResult (strip t, Row (List.map (fun (c, ts) -> (c, List.map strip ts)) r))
  | TSendable t -> TSendable (strip t)

(* A written type as nl source (for messages). *)
let rec ast_text (t : Ast.ty) =
  let app h xs = "(" ^ String.concat " " (h :: xs) ^ ")" in
  match t with
  | TVar v -> v
  | TName (p, n, []) -> String.concat "." (p @ [ n ])
  | TName (p, n, a) -> app (String.concat "." (p @ [ n ])) (List.map ast_text a)
  | TTuple ts -> app "tuple" (List.map ast_text ts)
  | TArrow (ps, r) -> app "->" (List.map (function Some x, t -> Printf.sprintf "(%s : %s)" x (ast_text t) | None, t -> ast_text t) ps @ [ ast_text r ])
  | TRefine (v, b, p) -> Printf.sprintf "{%s : %s | %s}" v (ast_text b) (Sexp.to_string p)
  | TResult (t, RowType e) -> app "result" [ ast_text t; ast_text e ]
  | TResult (t, Row _) -> app "result" [ ast_text t; "…" ]
  | TSendable t -> app "sendable" [ ast_text t ]

type ctx = {
  lift : Lift.env;
  defs : Tydefs.t;
  measures : string list list;
  types : (string list, tdecl) Hashtbl.t;
  fns : (string list, sigt) Hashtbl.t;
  vals : (string list, Ast.ty * string list) Hashtbl.t;
  mutable preds : (string list * string * Pred.pred) list;  (* module, name, pred *)
  mutable quals : (string list * template) list;  (* module, qualifier (06 §2.4) *)
  scopes : (string list, Pred.scope) Hashtbl.t;
  variance : Variance.t Lazy.t;
  mutable errors : Diag.t list;
  pnames : (Loc.span * int list * string, (Sexp.t * string list) list) Hashtbl.t;  (* Infer's resolution of written predicate atoms ({!pname_table}) *)
  exports : (string list, string list * sigt) Hashtbl.t;  (* a sig val of arrow type -> its module, the type clients see *)
  xvals : (string list, Ast.ty * string list) Hashtbl.t;  (* any other sig val -> the type clients see, its module *)
  visible : (string list, unit) Hashtbl.t;  (* the values a signature shows (qualified) *)
  mutable invs : inv list;  (* signature invariants, in declaration order *)
  mutable abstract : string list;  (* the canonical names of the measures a signature declares *)
  mods : (string list * Tast.top option) list;  (* every module, functor and application by path *)
  nli : (string * sigt) list;  (* the refined interop items' signatures, by OCaml name *)
  annots : (Loc.span * int list, Ast.ty) Hashtbl.t;  (* (: e T) by the node of e ({!Tast.file.annots}) *)
  nli_types : (string list, unit) Hashtbl.t;
      (* the qualified key of every type a prelude or imported .nli declares ({!Env.nli_type_keys}):
         a lookup that reaches one without a [types] entry (an opaque or unrefined .nli type) stops
         there, so a .nli signature's name never falls back to a user type *)
}

let report ctx (d : Diag.t) =
  (* a resolved spelling ([%C.mk]) reads as written *)
  let d = if String.contains d.message '%' then { d with message = Lift.unpercent d.message } else d in
  if not (List.exists (fun (e : Diag.t) -> e.primary.span = d.primary.span && e.message = d.message) ctx.errors) then
    ctx.errors <- d :: ctx.errors

let errors ctx = List.rev ctx.errors

(* What the variable [path.ml] denotes, as Infer resolved it ([def], {!Tast.Var}): names are never
   re-resolved here ({!Measure.binding}). *)
let binding def path ml = Measure.binding ~locals:[] def path ml

let head ctx def path ml =
  match binding def path ml with Top p when List.mem p ctx.measures -> `Measure p | Prelude -> `Prelude | _ -> `Other

(* Infer's resolution of written predicate atoms ({!Tast.file.pnames}), indexed by (span, path,
   text) and decided by the atom node itself: each copy an expansion makes of one atom is its own
   node, though copies may share span, mark and path (a macro argument placed in two scopes). A node
   with no entry of its own has no resolution, whatever its siblings have: Infer walked it and
   recorded nothing (an unbound name, a local), so it stays exactly as Infer left it. Two
   resolutions for one node is a broken invariant, never a choice: it fails loudly. *)
let ice (s : Sexp.t) x q q' =
  failwith
    (Printf.sprintf "internal error: predicate name `%s` at %s:%d:%d resolved to both %s and %s" x s.span.file s.span.start.line
       s.span.start.col (String.concat "." q') (String.concat "." q))

let pname_table pnames =
  let h = Hashtbl.create 16 in
  List.iter
    (fun ((s : Sexp.t), q) ->
      match s.node with
      | Atom (_, x) ->
          let key = (s.span, s.path, x) in
          let entries = Option.value (Hashtbl.find_opt h key) ~default:[] in
          (match List.find_opt (fun (a, _) -> a == s) entries with
          | Some (_, q') when q' <> q -> ice s x q q'
          | Some _ -> ()
          | None -> Hashtbl.replace h key ((s, q) :: entries))
      | List _ -> ())
    pnames;
  h

let pname_of ctx (s : Sexp.t) x =
  match Hashtbl.find_opt ctx.pnames (s.span, s.path, x) with
  | None | Some [] -> None
  | Some entries -> (
      match List.find_opt (fun (a, _) -> a == s) entries with
      | Some (_, q) -> Some q
      | None -> None)

(* The atoms of a written predicate Infer resolved take their {!Lift.resolved} spelling; a binder of
   the predicate keeps its own (binders shadow values). *)
let resolve_atoms ctx ~(binders : (string * sort) list) (s : Sexp.t) =
  if Hashtbl.length ctx.pnames = 0 then s
  else
    let rec go (s : Sexp.t) =
      match s.node with
      | Atom (Ident, x) when not (List.mem_assoc x binders) -> (
          match pname_of ctx s x with Some q -> { s with node = Atom (Ident, Lift.resolved q) } | None -> s)
      | Atom _ -> s
      | List (b, xs) -> { s with node = List (b, List.map go xs) }
    in
    go s

(* The sort of a written type ({!Pred.scope.tysort}), set below once types as written are known. *)
let tysort_fwd : (ctx -> string list -> Sexp.t -> sort option) ref = ref (fun _ _ _ -> None)

let scope ctx mp =
  match Hashtbl.find_opt ctx.scopes mp with
  | Some s -> s
  | None ->
      let base = Lift.scope ctx.lift ~mp ~binders:[] in
      let preds =
        List.map (fun (pm, n, p) -> ((if is_prefix pm mp then n else String.concat "." (pm @ [ n ])), p)) ctx.preds
      in
      let s = { base with preds; tysort = (fun t -> !tysort_fwd ctx mp t) } in
      Hashtbl.replace ctx.scopes mp s;
      s

type local = L of string | Opaque_local of int  (* a variable whose value is unknown: a binder made at its first use *)

(* Typed program code back to the s-expression of the predicate grammar it spells (assert bodies,
   inline pred bodies, invariants); [None] outside the grammar's shapes. Names are Infer's
   resolution ({!Lift.resolved} spellings); [alias] names the measures of a signature, which its own
   scope binds as locals (an invariant's body). *)
let rec quote ctx ~mp ?(alias = fun _ -> None) ~(local : string -> local option) (e : Tast.expr) : Sexp.t option =
  let all xs =
    List.fold_right (fun x acc -> Option.bind acc (fun l -> Option.map (fun x -> x :: l) (quote ctx ~mp ~alias ~local x))) xs (Some [])
  in
  match e.e with
  | Lit (LInt n) -> Some (atom Int (string_of_int n))
  | Lit (LBool b) -> Some (atom Bool (string_of_bool b))
  | Var { ml; path = []; _ } when local ml <> None -> ( match local ml with Some (L n) -> Some (ident n) | _ -> None)
  | Var { def = Some q; _ } when List.mem_assoc (Lift.resolved q) (scope ctx mp).consts -> Some (ident (Lift.resolved q))
  | Var _ -> None
  (* the quantifier sugar as Infer types it: [(%forall (lambda ((x : T)) p) l)]
     back to [(forall ((x : T)) l p)], at the node's own span (the numbering's source order) *)
  | App ({ e = Var { ml = ("%forall" | "%exists" | "%sum") as q; path = []; _ }; _ }, [ { e = Lambda ([ (x, xt) ], b); _ }; l ]) -> (
      let inner y = if y = x then Some (L x) else local y in
      match (quote ctx ~mp ~alias ~local l, quote ctx ~mp ~alias ~local:inner b) with
      | Some l, Some b ->
          let binder = slist [ slist [ ident x; ident ":"; ident (Ty.to_string xt) ] ] in
          Some { (slist [ ident (String.sub q 1 (String.length q - 1)); binder; l; b ]) with span = e.loc; path = e.path }
      | _ -> None)
  | App ({ e = Var { ml; path; def; _ }; _ }, args) when not (path = [] && local ml <> None) -> (
      let w = written ml path in
      let head =
        match (head ctx def path ml, alias ml) with
        | `Measure p, _ -> Some (Lift.resolved p)
        | `Other, Some p when path = [] && def = None -> Some (Lift.resolved p)
        | `Prelude, _ -> Some w
        | `Other, _ -> if List.mem_assoc w (scope ctx mp).preds then Some w else None
      in
      match head with Some h -> Option.map (fun xs -> slist (ident h :: xs)) (all args) | None -> None)
  (* a qualified label is quoted with the record type's full module path, resolved at check time *)
  | Field (r, f, false, fp) -> Option.map (fun q -> slist [ ident "."; q; ident (match (fp, Ty.repr r.ty) with [], _ -> f | _, TCon (p, _) when p.modpath <> [] -> String.concat "." (p.modpath @ [ f ]) | _ -> String.concat "." (fp @ [ f ])) ]) (quote ctx ~mp ~alias ~local r)
  | If (c, a, b) -> Option.map (fun xs -> slist (ident "if" :: xs)) (all [ c; a; b ])
  | Div (a, b) -> Option.map (fun xs -> slist (ident "/" :: xs)) (all [ a; b ])
  | Rem (a, b) -> Option.map (fun xs -> slist (ident "mod" :: xs)) (all [ a; b ])
  | Coerce (x, _) | Unsafe (x, _) -> quote ctx ~mp ~alias ~local x
  | _ -> None

(* The preds of a file in dependency order (06 §2.4: non-recursive). A cycle is reported once, at its
   first pred in declaration order, as [refine/bad-pred] "predicate `p` is recursive through `q`"; the
   preds on a cycle expand to [true] so nothing else is said about them. [quoted]: (module, name,
   pred, body) in declaration order; bodies name the others as {!scope} spells them. *)
let order_preds ctx quoted =
  let arr = Array.of_list quoted in
  let n = Array.length arr in
  let spell i j =
    let pm, nm, _, _ = arr.(j) and mp, _, _, _ = arr.(i) in
    if is_prefix pm mp then nm else String.concat "." (pm @ [ nm ])
  in
  let deps i =
    let _, _, (pr : Pred.pred), _ = arr.(i) in
    let acc = ref [] in
    let rec walk (s : Sexp.t) =
      match s.node with
      | List (_, ({ node = Atom (Ident, h); _ } :: _ as xs)) ->
          List.iter (fun j -> if spell i j = h && not (List.mem j !acc) then acc := !acc @ [ j ]) (List.init n Fun.id);
          List.iter walk xs
      | List (_, xs) -> List.iter walk xs
      | Atom _ -> ()
    in
    walk pr.body;
    !acc
  in
  let ds = Array.init n deps in
  let state = Array.make n 0 (* 0 new, 1 on the stack, 2 done *) and cyc = Array.make n false and order = ref [] in
  let reported = ref false in
  let rec dfs stack i =
    state.(i) <- 1;
    List.iter
      (fun j ->
        if state.(j) = 1 then begin
          let rec upto = function [] -> [] | k :: rest -> if k = j then [ k ] else k :: upto rest in
          let members = upto (i :: stack) in
          List.iter (fun k -> cyc.(k) <- true) members;
          if not !reported then begin
            reported := true;
            let first = List.fold_left min Stdlib.max_int members in
            let through =
              match List.find_opt (fun k -> k <> first && List.mem k ds.(first)) members with Some k -> k | None -> first
            in
            let _, nm, _, (b : Tast.expr) = arr.(first) and _, nm2, _, _ = arr.(through) in
            report ctx
              (Diag.make ~code:"refine/bad-pred" ~span:b.loc ~path:b.path
                 (Printf.sprintf "predicate `%s` is recursive through `%s`" nm nm2))
          end
        end
        else if state.(j) = 0 then dfs (i :: stack) j)
      ds.(i);
    state.(i) <- 2;
    order := i :: !order
  in
  for i = 0 to n - 1 do if state.(i) = 0 then dfs [] i done;
  List.rev_map
    (fun i ->
      let mp, nm, (pr : Pred.pred), _ = arr.(i) in
      (mp, nm, if cyc.(i) then { pr with body = ident "true" } else pr))
    !order

(* A signature's val as a callee signature, when its written type is an arrow. *)
let sigt_of_written ~mp ~qual name (t : Ast.ty) =
  match t with
  | TArrow (ps, r) -> Some { sname = name; smp = mp; sparams = ps; sdefaults = []; sret = r; srequires = []; sensures = []; sdecreases = None; squal = qual }
  | _ -> None

(* Every module, functor and functor application of the file by path, with its top. *)
let rec module_paths mp (ts : Tast.top list) =
  List.concat_map
    (function
      | Tast.TModule { name; body; _ } as m -> (mp @ [ name ], Some m) :: module_paths (mp @ [ name ]) body
      | TFunctor { name; body; _ } as f -> (mp @ [ name ], Some f) :: module_paths (mp @ [ name ]) body
      | TModuleApp { name; _ } as a -> [ (mp @ [ name ], Some a) ]
      | _ -> [])
    ts

(* The module [path] written in module [mp]: the innermost enclosing scope that has it. *)
let resolve_module mods mp path =
  List.find_map
    (fun k -> let p = List.filteri (fun i _ -> i < k) mp @ path in if List.mem_assoc p mods then Some p else None)
    (List.rev (List.init (List.length mp + 1) Fun.id))

(* The values a functor application [N = (F A)] has: those of F's result signature, else F's body's. *)
let app_values mods mp (fp, fname) n =
  match Option.bind (resolve_module mods mp (fp @ [ fname ])) (fun p -> Option.map (fun f -> (p, f)) (Option.join (List.assoc_opt p mods))) with
  | Some (fpath, Tast.TFunctor { sg = Some items; _ }) -> Some (fpath, `Sig items, List.filter_map (function Tast.SigVal (v, _, _) -> Some (n @ [ v ]) | _ -> None) items)
  | Some (fpath, TFunctor { body; _ }) -> Some (fpath, `Body body, Measure.values n body)
  | _ -> None

(* A quoted predicate as it reads in module [mp]: {!Lift.resolved} spellings back to names
   (unqualified within [mp]). *)
let written_text mp (s : Sexp.t) =
  let prefix = match mp with [] -> "%" | _ -> "%" ^ String.concat "." mp ^ "." in
  let rec go (s : Sexp.t) =
    match s.node with
    | Atom (Ident, x) when String.length x > 1 && x.[0] = '%' ->
        let n = String.length prefix in
        let x' = if String.length x > n && String.sub x 0 n = prefix then String.sub x n (String.length x - n) else String.sub x 1 (String.length x - 1) in
        { s with node = Atom (Ident, x') }
    | List (b, xs) -> { s with node = List (b, List.map go xs) }
    | _ -> s
  in
  Sexp.to_string (go s)

let make ~measures ?quants (file : Tast.file) =
  let mods = module_paths [] file.tops in
  let ctx =
    {
      lift = Lift.make ~measures ?quants file;
      defs = Tydefs.make file;
      measures;
      types = Hashtbl.create 16;
      fns = Hashtbl.create 16;
      vals = Hashtbl.create 16;
      preds = [];
      quals = [];
      scopes = Hashtbl.create 4;
      variance = lazy (Variance.table (Tydefs.make file));
      errors = [];
      pnames = pname_table file.pnames;
      nli = nli_sigs file;
      annots = (let h = Hashtbl.create 4 in List.iter (fun (k, t) -> Hashtbl.replace h k t) file.annots; h);
      nli_types =
        (let h = Hashtbl.create 16 in
         let keys =
           Env.prelude_type_keys ()
           @ List.concat_map (fun (i : Tast.import) -> Env.nli_type_keys ~modpath:(String.split_on_char '.' i.imodule) i.iitems) file.imports
         in
         List.iter (fun k -> Hashtbl.replace h k ()) keys;
         h);
      exports = Hashtbl.create 16;
      xvals = Hashtbl.create 4;
      visible = Hashtbl.create 16;
      invs = [];
      abstract = [];
      mods;
    }
  in
  let pending = ref [] and qpending = ref [] and ipending = ref [] in
  (* a signature of module [m] (06 §7.5): what clients see of its vals, its abstract measures, its
     invariants (their binder's type with the signature's own types as the module's) *)
  let sig_info m (items : Tast.sig_item list) =
    let own = List.filter_map (function Tast.SigType (n, _, _, _, _) -> Some n | _ -> None) items in
    let rec qualify (t : Ty.t) =
      match Ty.repr t with
      | TCon ({ modpath = []; name }, args) when List.mem name own -> Ty.TCon ({ modpath = m; name }, List.map qualify args)
      | TCon (p, args) -> TCon (p, List.map qualify args)
      | TTuple ts -> TTuple (List.map qualify ts)
      | t -> t
    in
    List.iter
      (function
        | Tast.SigVal (n, _, { wty = w; _ }) -> (
            Hashtbl.replace ctx.visible (m @ [ n ]) ();
            match sigt_of_written ~mp:m ~qual:(m @ [ n ]) n w with
            | Some sg -> Hashtbl.replace ctx.exports (m @ [ n ]) (m, sg)
            | None -> Hashtbl.replace ctx.xvals (m @ [ n ]) (w, m))
        | SigMeasure (n, _, _, _) -> ctx.abstract <- String.concat "." (m @ [ n ]) :: ctx.abstract
        | SigInvariant { binder = x, t; wbinder; body } ->
            let ms = List.filter_map (function Tast.SigMeasure (n, _, _, _) -> Some n | _ -> None) items in
            ipending := (m, x, qualify t, t, strip wbinder, body, ms) :: !ipending
        | SigType _ -> ())
      items
  in
  (* a functor parameter [pm = F.X]: its signature's vals are what the body assumes of it *)
  let param_info pm (items : Tast.sig_item list) =
    List.iter
      (function
        | Tast.SigVal (n, _, { wty = w; _ }) -> (
            match sigt_of_written ~mp:pm ~qual:(pm @ [ n ]) n w with
            | Some sg -> Hashtbl.replace ctx.fns (pm @ [ n ]) sg
            | None -> Hashtbl.replace ctx.vals (pm @ [ n ]) (w, pm))
        | _ -> ())
      items
  in
  let rec walk mp (ts : Tast.top list) =
    List.iter
      (function
        | Tast.TType ds -> List.iter (fun (d : Ast.tydecl) -> Hashtbl.replace ctx.types (mp @ [ d.tname.name ]) { tmp = mp; decl = d }) ds
        | TOpen (opened, _) ->
            (* (open M): the refined aliases of M's .nli answer to their unqualified names here, unless
               a type of this module already holds the name (a later declaration replaces the seed) *)
            List.iter
              (fun (amp, (d : Ast.tydecl)) ->
                let key = mp @ [ d.tname.name ] in
                (* the most recent open wins over an earlier open's seed (as opened vals shadow); a type
                   this module declares (its tmp is the module itself) is never displaced *)
                match Hashtbl.find_opt ctx.types key with
                | Some { tmp; _ } when tmp = mp -> ()
                | _ -> if amp = opened then Hashtbl.replace ctx.types key { tmp = amp; decl = d })
              (Env.prelude_aliases () @ file.nli_aliases)
        | TFn fs -> List.iter (fun (f : Tast.fn) -> Hashtbl.replace ctx.fns (mp @ [ f.name ]) (sig_of mp f)) fs
        | TVal { name; rty; _ } -> Hashtbl.replace ctx.vals (mp @ [ name ]) (rty, mp)
        | TPred { name; params; body } -> pending := (mp, name, params, body) :: !pending
        | TQualifier { params; body; _ } -> qpending := (mp, params, body) :: !qpending
        | TModule { name; sg; body; _ } ->
            walk (mp @ [ name ]) body;
            Option.iter (sig_info (mp @ [ name ])) sg
        | TFunctor { name; params; sg; body; _ } ->
            let m = mp @ [ name ] in
            List.iter (fun (x, _, items) -> param_info (m @ [ x ]) items) params;
            walk m body;
            Option.iter (sig_info m) sg
        | TModuleApp { name; functor_; _ } -> (
            (* clients of N = (F A) see F's result signature, else F's body, written in F *)
            let n = mp @ [ name ] in
            match app_values mods mp functor_ n with
            | Some (fpath, `Sig items, _) ->
                List.iter
                  (function
                    | Tast.SigVal (v, _, { wty = w; _ }) -> (
                        match sigt_of_written ~mp:fpath ~qual:(n @ [ v ]) v w with
                        | Some sg -> Hashtbl.replace ctx.exports (n @ [ v ]) (n, sg)
                        | None -> Hashtbl.replace ctx.xvals (n @ [ v ]) (w, fpath))
                    | _ -> ())
                  items
            | Some (fpath, `Body body, _) ->
                List.iter
                  (function
                    | Tast.TFn fs -> List.iter (fun (f : Tast.fn) -> Hashtbl.replace ctx.fns (n @ [ f.name ]) { (sig_of fpath f) with squal = n @ [ f.name ] }) fs
                    | TVal { name; rty; _ } -> Hashtbl.replace ctx.vals (n @ [ name ]) (rty, fpath)
                    | _ -> ())
                  body
            | None -> ())
        | _ -> ())
      ts
  in
  (* the refined aliases of the prelude and of the imports under their qualified keys ([Decimal.cents],
     [Dd.cents]). They are applied after the walk, so a user declaration under the same key (a root
     [(module Decimal (type cents ..))]) never displaces them: a .nli signature resolves against its own
     .nli, as the typer lets a prelude module's types win over a same-named user module. The unqualified
     seeds of an [(open M)] are the walk's, where a type the module declares still wins. *)
  walk [] file.tops;
  (* a user type under a key a .nli declares unrefined (opaque, a record, a plain alias) is dropped
     too: [find_type] then stops at the .nli's name instead of reading the user's declaration *)
  Hashtbl.iter (fun k () -> Hashtbl.remove ctx.types k) ctx.nli_types;
  List.iter (fun (mp, (d : Ast.tydecl)) -> Hashtbl.replace ctx.types (mp @ [ d.tname.name ]) { tmp = mp; decl = d }) (Env.prelude_aliases () @ file.nli_aliases);
  Option.iter (sig_info []) file.file_sig;
  (* inline preds (06 §2.4): every pred name is visible while the bodies are quoted, so a body may
     name another pred; [order_preds] rejects a cycle and orders the rest dependencies first, so each
     body sees (and [Pred.expand] inlines) only the preds before it *)
  let pend = List.rev !pending in
  let placeholder = { Pred.params = []; body = ident "true" } in
  ctx.preds <- List.map (fun (mp, name, _, _) -> (mp, name, placeholder)) pend;
  Hashtbl.reset ctx.scopes;
  let quoted =
    List.filter_map
      (fun (mp, name, params, (body : Tast.expr)) ->
        let local x = if List.mem_assoc x params then Some (L x) else None in
        Option.map
          (fun b -> (mp, name, { Pred.params = List.map (fun (x, t) -> (x, sort_of t)) params; body = b }, body))
          (quote ctx ~mp ~local body))
      pend
  in
  ctx.preds <- order_preds ctx quoted;
  Hashtbl.reset ctx.scopes;
  (* qualifiers (06 §2.4): the first parameter is the value refined *)
  List.iter
    (fun (mp, params, (body : Tast.expr)) ->
      let local x = if List.mem_assoc x params then Some (L x) else None in
      let binders = List.map (fun (x, t) -> (x, sort_of t)) params in
      match quote ctx ~mp ~local body with
      | Some b -> (
          match Pred.parse { (scope ctx mp) with binders } { b with span = body.loc; path = body.path } with
          | Ok p -> ctx.quals <- ctx.quals @ [ (mp, { tprop = p; tvars = binders; tvalue = Option.map fst (List.nth_opt binders 0) }) ]
          | Error d -> report ctx d)
      | None ->
          report ctx
            (Diag.make ~code:"refine/bad-pred" ~span:body.loc ~path:body.path
               "this qualifier is not in the predicate grammar (06 §2.3): it is not a candidate"))
    (List.rev !qpending);
  (* signature invariants (06 §7.5), as predicates over their binder written in the module *)
  List.iter
    (fun (m, x, t, shown, wty, (body : Tast.expr), ms) ->
      let local y = if y = x then Some (L x) else None in
      let alias n = if List.mem n ms && List.mem (m @ [ n ]) ctx.measures then Some (m @ [ n ]) else None in
      match quote ctx ~mp:m ~alias ~local body with
      | Some b ->
          ctx.invs <-
            ctx.invs @ [ { imod = m; isort = sort_of t; ibinder = x; ipred = { b with span = body.loc; path = body.path }; ishown = Ty.to_string shown; itext = written_text m b; iwty = wty; ik = List.length ctx.invs } ]
      | None ->
          report ctx
            (Diag.make ~code:"refine/bad-pred" ~span:body.loc ~path:body.path
               "this invariant is not in the predicate grammar (06 §2.3): it is neither checked nor assumed"))
    (List.rev !ipending);
  ctx

(* ---------- the numbering of generated measures ---------- *)

(* The spans of the file's signatures: the file sig, named sigs, the predicates of module, functor and
   functor-parameter sig vals, and their invariants. *)
let sig_spans (file : Tast.file) =
  let rec preds (t : Ast.ty) =
    match t with
    | TRefine (_, b, p) -> p.span :: preds b
    | TName (_, _, a) | TTuple a -> List.concat_map preds a
    | TArrow (a, r) -> List.concat_map (fun (_, t) -> preds t) a @ preds r
    | TResult (t, RowType e) -> preds t @ preds e
    | TResult (t, Row r) -> preds t @ List.concat_map (fun (_, ts) -> List.concat_map preds ts) r
    | TSendable t -> preds t
    | TVar _ -> []
  in
  let items is = List.concat_map (function Tast.SigVal (_, _, { wty; _ }) -> preds wty | SigInvariant { body; _ } -> [ body.loc ] | _ -> []) is in
  let opt = function Some is -> items is | None -> [] in
  let rec tops ts =
    List.concat_map
      (function
        | Tast.TModule { sg; body; _ } -> opt sg @ tops body
        | TFunctor { params; sg; body; _ } -> List.concat_map (fun (_, _, is) -> items is) params @ opt sg @ tops body
        | TSig { items = is; site = sp, _; _ } -> sp :: items is
        | _ -> [])
      ts
  in
  (match file.sig_site with Some (sp, _) -> [ sp ] | None -> []) @ opt file.file_sig @ tops file.tops

let quant_numbering ctx (file : Tast.file) =
  let sigs = sig_spans file in
  let inside (a : Loc.span) (b : Loc.span) = a.file = b.file && b.start.off <= a.start.off && a.stop.off <= b.stop.off in
  let pos (q : Pred.quant) =
    let sp = q.written.span in
    ((if sp = Loc.dummy then 2 else if List.exists (inside sp) sigs then 0 else 1), sp.file, sp.start.off, q.key)
  in
  let first =
    List.fold_left
      (fun acc (q : Pred.quant) ->
        match List.assoc_opt q.key acc with
        | Some q' when compare (pos q') (pos q) <= 0 -> acc
        | _ -> (q.key, q) :: List.remove_assoc q.key acc)
      [] (Lift.occurrences ctx.lift)
  in
  let count = Hashtbl.create 3 in
  List.map
    (fun (_, (q : Pred.quant)) ->
      let k = Pred.kind_name q.kind in
      let n = 1 + Option.value (Hashtbl.find_opt count k) ~default:0 in
      Hashtbl.replace count k n;
      (Printf.sprintf "%%%s_%d" k n, q))
    (List.sort (fun (_, a) (_, b) -> compare (pos a) (pos b)) first)

(* ---------- types as written ---------- *)

let find_type ctx mp path n =
  let rec go k =
    if k < 0 then None
    else
      let pre = List.filteri (fun i _ -> i < k) mp in
      let key = pre @ path @ [ n ] in
      match Hashtbl.find_opt ctx.types key with Some d -> Some d | None -> if Hashtbl.mem ctx.nli_types key then None else go (k - 1)
  in
  go (List.length mp)

(* The sort of the written type [t] in module [mp]: aliases expanded, refinements dropped, a declared
   type by its path; [None] for anything unresolved (a type variable, an arrow, an abstract type). *)
let rec ast_sort ctx mp depth (t : Ast.ty) : sort option =
  let all ts = List.fold_right (fun t acc -> match (ast_sort ctx mp (depth + 1) t, acc) with Some s, Some l -> Some (s :: l) | _ -> None) ts (Some []) in
  let named n args = Some (match args with [] -> (match n with "int" -> Int | "bool" -> Bool | _ -> U n) | _ -> U (n ^ "<" ^ String.concat "," (List.map sort_name args) ^ ">")) in
  if depth > 32 then None
  else
    match t with
    | TRefine (_, b, _) -> ast_sort ctx mp (depth + 1) b
    | TTuple ts -> Option.bind (all ts) (fun ss -> named "tuple" ss)
    | TName (p, n, args) -> (
        match find_type ctx mp p n with
        | Some { tmp; decl = { tdef = Alias b; tparams; _ } } ->
            let b = if List.length tparams = List.length args then subst_ast (List.combine tparams args) b else b in
            ast_sort ctx tmp (depth + 1) b
        | Some { tmp; decl = { tdef = Record _ | Variant _; tname; _ } } ->
            Option.bind (all args) (fun ss -> named (String.concat "." (tmp @ [ tname.name ])) ss)
        | Some _ -> None
        | None -> if p = [] && List.mem n [ "int"; "bool"; "string"; "char"; "unit"; "list"; "option"; "array"; "iarray"; "result" ] then Option.bind (all args) (fun ss -> named n ss) else None)
    | _ -> None

and subst_ast sub (t : Ast.ty) : Ast.ty =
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

let () =
  tysort_fwd :=
    fun ctx mp (t : Sexp.t) ->
      (* a quoted node (dummy span) was typed by Infer already *)
      if t.span = Loc.dummy then None
      else match Core_parse.ty t with Ok t -> ast_sort ctx mp 0 t | Error _ -> None

(* Does the written type mention one of the type parameters [ps]? *)
let rec mentions ps (t : Ast.ty) =
  match t with
  | TVar n -> List.mem n ps
  | TName (_, n, a) -> (a = [] && List.mem n ps) || List.exists (mentions ps) a
  | TTuple ts -> List.exists (mentions ps) ts
  | TArrow (a, r) -> List.exists (fun (_, t) -> mentions ps t) a || mentions ps r
  | TRefine (_, b, _) -> mentions ps b
  | TResult (t, RowType e) -> mentions ps t || mentions ps e
  | TResult (t, Row r) -> mentions ps t || List.exists (fun (_, ts) -> List.exists (mentions ps) ts) r
  | TSendable t -> mentions ps t

(* Might a value of this type contain a float (or a function, or an unknown)? Program [=] on it is
   then not logic equality (a NaN is not [=] to itself), so it gives no hypothesis. *)
let may_float defs (t : Ty.t) =
  let rec go seen (t : Ty.t) =
    match Ty.repr t with
    | TCon ({ modpath = []; name = "int" | "bool" | "char" | "string" | "unit" }, []) -> false
    | TCon ({ modpath = []; name = "float" }, _) -> true
    | TCon (p, []) when Ty.is_abstract p -> true  (* a locally abstract type may stand for float *)
    | TCon (p, args) -> (
        let key = Ty.path_to_string p in
        if List.mem key seen then List.exists (go seen) args
        else
          let seen = key :: seen in
          match Tydefs.find defs key with
          | Some { dparams; ddef; _ } when List.length dparams = List.length args -> (
              let sub = Ty.subst (List.combine dparams args) in
              match ddef with
              | `Variant cs -> List.exists (fun (_, ts) -> List.exists (fun t -> go seen (sub t)) ts) cs
              | `Record fs -> List.exists (fun (_, t, _) -> go seen (sub t)) fs
              | `Alias t -> go seen (sub t)
              | `Gadt _ -> true  (* no constructor theory for a GADT: conservative *)
              | `Abstract -> args = [] || List.exists (go seen) args)
          | _ -> args = [] || List.exists (go seen) args)
    | TTuple ts -> List.exists (go seen) ts
    | TArrow _ | TVar _ | TRow _ -> true
  in
  go [] t

(* The top-level refinements of a written type (aliases expanded: (binder, predicate, the module it
   is written in)), and the structural type under them with its module. *)
let rec split ctx ~mp depth (t : Ast.ty) : (string * Sexp.t * string list) list * Ast.ty * string list =
  if depth > 32 then ([], t, mp)
  else
    match t with
    | TRefine (v, b, p) ->
        let ps, s, smp = split ctx ~mp (depth + 1) b in
        (ps @ [ (v, p, mp) ], s, smp)
    | TVar n | TName (_, n, _) -> (
        let path, args = match t with TName (p, _, a) -> (p, a) | _ -> ([], []) in
        match find_type ctx mp path n with
        | Some { tmp; decl = { tdef = Alias body; tparams; _ } } ->
            let body = if List.length tparams = List.length args then subst_ast (List.combine tparams args) body else body in
            split ctx ~mp:tmp (depth + 1) body
        | _ -> ([], t, mp))
    | TSendable b -> split ctx ~mp (depth + 1) b  (* a domain-crossing requirement, no refinement (07 §6) *)
    | _ -> ([], t, mp)

let preds_of ctx ~mp t = let ps, _, _ = split ctx ~mp 0 t in ps

(* {!sigt_of_written} through aliases: a sig val whose written type is an alias of an arrow is that
   arrow, read in the alias's module (a refined arrow alias is not silently skipped). *)
let sig_arrow ctx ~mp ~qual name (t : Ast.ty) =
  match sigt_of_written ~mp ~qual name t with
  | Some sg -> Some sg
  | None -> (
      match split ctx ~mp 0 t with
      | [], (TArrow _ as a), amp -> sigt_of_written ~mp:amp ~qual name a
      | _ -> None)

let positions : Ast.ty -> Ast.ty list = function
  | TResult (t, RowType e) -> [ t; e ]
  | TResult (t, Row _) -> [ t ]
  | TName (_, _, a) -> a
  | TTuple ts -> ts
  | _ -> []

let same_head (a : Ast.ty) (b : Ast.ty) =
  match (a, b) with
  | TResult _, TResult _ -> true
  | TName (p, n, x), TName (q, m, y) -> p = q && n = m && List.length x = List.length y
  | TTuple x, TTuple y -> List.length x = List.length y
  | _ -> false

(* Does a refinement occur strictly inside the type (under a type constructor)? A component that is
   a refined arrow counts (a function value stored there is checked). *)
let rec deep ctx ~mp t =
  let _, s, smp = split ctx ~mp 0 t in
  List.exists (fun p -> preds_of ctx ~mp:smp p <> [] || refined_arrow ctx ~mp:smp p || deep ctx ~mp:smp p) (positions s)

(* Is the written type an arrow with a refinement in a parameter or the result? *)
and refined_arrow ctx ~mp t =
  match split ctx ~mp 0 t with
  | _, TArrow (ps, r), smp -> List.exists (fun (_, p) -> has_refinement ctx ~mp:smp p) ps || has_refinement ctx ~mp:smp r
  | _ -> false

(* Does the written type carry a refinement anywhere: at its top, inside it, or in an arrow's
   parameters or result? *)
and has_refinement ctx ~mp t =
  preds_of ctx ~mp t <> [] || deep ctx ~mp t
  ||
  match split ctx ~mp 0 t with
  | _, TArrow (ps, r), smp -> List.exists (fun (_, p) -> has_refinement ctx ~mp:smp p) ps || has_refinement ctx ~mp:smp r
  | _, s, smp -> List.exists (has_refinement ctx ~mp:smp) (positions s)

(* The declaration of a program type. *)
let decl_of ctx (ty : Ty.t) =
  match Ty.repr ty with
  | TCon (p, args) -> Option.map (fun d -> (d, args)) (Hashtbl.find_opt ctx.types (p.modpath @ [ p.name ]))
  | _ -> None

(* A GADT constructor's own variables by their written names (Tydefs), at the instance [ty]. *)
let gadt_vars ctx (ty : Ty.t) c =
  match Ty.repr ty with
  | TCon (p, _) when not (Ty.is_abstract p) -> (
      match Tydefs.find ctx.defs (Ty.path_to_string p) with
      | Some { ddef = `Gadt gs; _ } -> List.find_map (fun (g, vs, _, _) -> if g = c then Some (List.map fst vs) else None) gs
      | _ -> None)
  | _ -> None

(* 06 §2.2: a product of a callee's contract whose operand became a literal by substitution keeps its
   [mul] term (so congruence with other products of the same operands survives) and gains the ground
   link [mul k y = k times y] as a scale; the literal scaling is then linear. Pred lowers a written literal
   factor to a scale, so every [MulU] with a literal operand in a substituted fact came from here. *)
let literal_links (props : prop list) : prop list =
  let acc = ref [] in
  let add p = if not (List.mem p !acc) then acc := p :: !acc in
  let rec term t =
    match t with
    | Num _ | Var _ -> ()
    | MulU (a, b) ->
        (match (a, b) with
         | Num k, y | y, Num k -> add (Eq (t, Scale (k, y)))
         | _ -> ());
        term a; term b
    | Add (a, b) | Sub (a, b) | MulW (a, b) | DivU (a, b) | RemU (a, b) -> term a; term b
    | Neg a | Scale (_, a) | Div (a, _) | Mod (a, _) | Field (a, _, _) -> term a
    | Measure (_, _, args) -> List.iter term args
    | Ite (c, a, b) -> prop c; term a; term b
    | Prop p -> prop p
  and prop p =
    match p with
    | True | False -> ()
    | Holds t | In_range t -> term t
    | Not a -> prop a
    | And ps | Or ps -> List.iter prop ps
    | Imp (a, b) | Iff (a, b) -> prop a; prop b
    | PIte (c, a, b) -> prop c; prop a; prop b
    | Eq (a, b) | Lt (a, b) | Le (a, b) | Gt (a, b) | Ge (a, b) -> term a; term b
  in
  List.iter prop props;
  List.rev !acc

(* Does a refinement of the written type [t] (at its top, inside it, or in an arrow's parameters or
   result; aliases expanded) refine a type that mentions one of the variables [vs]? (06 §7.2: v0
   refines closed GADT constructor argument types only.) *)
let rec refined_open ctx ~mp vs (t : Ast.ty) =
  let ps, s, smp = split ctx ~mp 0 t in
  (ps <> [] && mentions vs s)
  ||
  match s with
  | TArrow (a, r) ->
      (* a refinement in a later parameter or the result may name an earlier named parameter: open
         when one in scope has a type mentioning a constructor variable *)
      let rec params dep = function
        | [] -> (dep && has_refinement ctx ~mp:smp r) || refined_open ctx ~mp:smp vs r
        | (n, p) :: rest ->
            (dep && has_refinement ctx ~mp:smp p) || refined_open ctx ~mp:smp vs p
            || params (dep || (n <> None && mentions vs p)) rest
      in
      params false a
  | _ -> List.exists (refined_open ctx ~mp:smp vs) (positions s)

(* The written type standing for a refined GADT argument over a type variable (reported
   [refine/unsupported] by {!gadt_decl_checks}): nothing is known or checked of it. *)
let unsupported_arg : Ast.ty = TName ([], "%unsupported", [])

(* The written types of constructor [c]'s arguments, with their module. *)
let ctor_decl_args ctx ty c =
  match decl_of ctx ty with
  | Some ({ tmp; decl = { tdef = Variant (cs, _); _ } }, _) -> ( match List.assoc_opt c cs with Some ts -> Some (List.map (fun t -> (t, tmp)) ts) | None -> None)
  | Some ({ tmp; decl = { tdef = Gadt gs; _ } }, _) -> (
      (* a GADT constructor's written argument types: a closed one's refinements are
         checked at construction and assumed in the arm, like a variant's *)
      match List.find_opt (fun (g : Ast.gctor) -> g.gname.name = c) gs with
      | Some g ->
          let vs = Option.value (gadt_vars ctx ty c) ~default:[] in
          Some (List.map (fun (_, t) -> ((if refined_open ctx ~mp:tmp vs t then unsupported_arg else t), tmp)) g.gargs)
      | None -> None)
  | _ -> None

let field_decl ctx ty f =
  match decl_of ctx ty with
  | Some ({ tmp; decl = { tdef = Record fs; _ } }, _) ->
      List.find_map (fun (fd : Ast.field) -> if fd.fname.name = f then Some (fd.fty, tmp) else None) fs
  | _ -> None

(* The bindings of the variables [ids] that make the pattern type [pat] the instance [inst], as far
   as their shapes agree (a mismatched position binds nothing): a one-way match, no cell is linked. *)
let one_way ids (pat : Ty.t) (inst : Ty.t) =
  let rec go sub (p : Ty.t) (i : Ty.t) =
    match (Ty.repr p, Ty.repr i) with
    | TVar { contents = Unbound (id, _) }, i when List.mem id ids -> if List.mem_assoc id sub then sub else (id, i) :: sub
    | TCon (a, ps), TCon (b, is) when a = b && List.compare_lengths ps is = 0 -> List.fold_left2 go sub ps is
    | TArrow (_, a, r), TArrow (_, a', r') -> go (go sub a a') r r'
    | TTuple ps, TTuple is when List.compare_lengths ps is = 0 -> List.fold_left2 go sub ps is
    | _ -> sub
  in
  go [] pat inst

(* The program types of constructor [c]'s arguments at the instance [ty]. *)
let ctor_arg_tys ctx (ty : Ty.t) c =
  match Ty.repr ty with
  | TCon (p, args) when not (Ty.is_abstract p) -> (
      match Tydefs.find ctx.defs (Ty.path_to_string p) with
      | Some { dparams; ddef = `Variant cs; _ } when List.length dparams = List.length args -> (
          match List.assoc_opt c cs with Some ts -> Some (List.map (Ty.subst (List.combine dparams args)) ts) | None -> None)
      | Some { ddef = `Gadt gs; _ } -> (
          (* one-way match of the constructor's result against the instance (never unified), then
             its arguments substituted; a variable the instance does not determine keeps its cell *)
          match List.find_opt (fun (g, _, _, _) -> g = c) gs with
          | Some (_, vs, targs, res) ->
              let sub = one_way (List.map snd vs) res ty in
              Some (List.map (Ty.subst sub) targs)
          | None -> None)
      | _ -> None)
  | _ -> None

(* The expected written types of a constructor's arguments, from the expected type. *)
let components ctx ~mp (t : Ast.ty) c n : (Ast.ty * string list) option list =
  let _, s, smp = split ctx ~mp 0 t in
  (* a one-letter type name is written as a type variable ([w]); a declared one is the type *)
  let s = match s with TVar n when find_type ctx smp [] n <> None -> Ast.TName ([], n, []) | s -> s in
  let some x = Some (x, smp) in
  let res =
    match (s, c) with
    | TResult (t, _), "Ok" -> [ some t ]
    | TResult (_, RowType e), "Error" -> [ some e ]
    | TName ([], "option", [ t ]), "Some" -> [ some t ]
    | TName ([], "list", [ t ]), "::" -> [ some t; some s ]
    | TTuple ts, "%tuple" -> List.map some ts
    | TName (path, name, args), _ -> (
        match find_type ctx smp path name with
        | Some { tmp; decl = { tdef = Variant (cs, _); tparams; _ } } when List.length tparams = List.length args -> (
            match List.assoc_opt c cs with
            | Some ts -> List.map (fun t -> Some (subst_ast (List.combine tparams args) t, tmp)) ts
            | None -> [])
        | _ -> [])
    | _ -> []
  in
  if List.length res = n then res else List.init n (fun _ -> None)

(* ---------- per function ---------- *)

type st = {
  ctx : ctx;
  fname : string; [@warning "-69"]
  mutable obls : obligation list;
  mutable ks : kconstraint list;
  mutable kcl : (string * kclause) list;  (* κ -> a clause, newest first *)
  mutable tmpls : template list;  (* signature atoms of the fn and its direct callees, newest first *)
  mutable callees : string list;
  shown_as : (string, term) Hashtbl.t;  (* %k -> its defining term *)
  srcs : (string, Loc.span) Hashtbl.t;  (* %k -> the source span of its expression *)
  names : (string, string) Hashtbl.t;  (* a binder -> its name as written, when it has one (shadowed [x%2] -> [x]) *)
  mutable counter : int;
  used : (string, unit) Hashtbl.t;
  mutable decls : (string * sort) list;
  mutable hinted : string option;
  lazies : (int, string * sort) Hashtbl.t;  (* Opaque_local id -> its binder, once used *)
  mutable lazy_id : int;
  rec_sites : (Loc.span * int list) list;
  mutable annotating : (Loc.span * int list) list;  (* the annotations being checked (their nodes) *)
  dec : term option;  (* the fn's decreases measure over its parameters *)
  budget : int option;
  mutable abstracts : (string * Ty.path) list;  (* the locally abstract types of the fn being checked, by written name *)
}

let new_st_ ctx =
  { ctx; fname = ""; obls = []; ks = []; kcl = []; tmpls = []; callees = []; shown_as = Hashtbl.create 1; srcs = Hashtbl.create 1; names = Hashtbl.create 1;
    counter = 0; used = Hashtbl.create 1; decls = []; hinted = None; lazies = Hashtbl.create 1; lazy_id = 0; rec_sites = []; annotating = []; dec = None;
    budget = None; abstracts = [] }

(* The κs of a lambda: one per parameter, one for the result over [v] and the parameters. *)
type lam = { lparams : string list; lres : string }

(* The binders a written type names besides its own refinement binders (a callee's named
   parameters), with the terms they stand for. *)
type asub = { ascope : (string * sort) list; asub : (string * term) list }

let no_asub = { ascope = []; asub = [] }

type env = {
  binders : binder list;  (* innermost first *)
  names : (string * local) list;  (* program local -> logic name *)
  hyps : prop list;  (* newest first *)
  cfacts : ctor_fact list;  (* newest first: the constructor facts in scope *)
  asts : (string * (Ast.ty * string list)) list;  (* binder -> its written type *)
  asubs : (string * asub) list;  (* binder -> what its written type's other binders stand for *)
  lams : (string * lam) list;  (* a let-bound lambda (its logic name) -> its κs *)
  tuples : (string * term list) list;  (* a tuple literal's binder -> the terms of its components *)
  mp : string list;
}

type value = T of term * sort | P of prop | Opaque

(* What the result of an expression must satisfy (check mode): its written type [ty] (whose
   top-level refinements are checked when [top]), further predicates [extra] (ensures, binder
   [result]), the other binders they may name ([scope]) and their values ([sub]). *)
type spec = {
  ty : Ast.ty;
  tmp : string list;
  extra : (string * Sexp.t * string list) list;
  scope : (string * sort) list;
  sub : (string * term) list;
  origin : string;
  code : string;
  top : bool;
  pty : Ty.t option;  (* the program type at the position, when known (a fn's result, a call's argument) *)
  vars : (string * Ty.t) list;
      (* the program types of [ty]'s type variables at this site (the fn's locally abstract constants,
         a callee's instantiation); a component spec keeps them. The spec's sort is [pty]'s, else
         [ty]'s program type under [vars] ({!spec_ty}), never the value's *)
}

let of_var x s = if s = Bool then P (Holds (Var x)) else T (Var x, s)
let of_term t s = if s = Bool then P (match t with Prop p -> p | t -> Holds t) else T (t, s)
let term_of = function T (t, _) -> Some t | P (Holds t) -> Some t | P p -> Some (Prop p) | Opaque -> None
let prop_of = function P p -> p | _ -> True
let holds = function Prop p -> p | t -> Holds t

let add_cfact env (f : ctor_fact) = if List.mem f env.cfacts then env else { env with cfacts = f :: env.cfacts }

let add_hyp env p =
  match p with True | And [] -> env | _ -> if List.mem p env.hyps then env else { env with hyps = p :: env.hyps }

let claim st n = Hashtbl.replace st.used n ()

let fresh_logic st x =
  if not (Hashtbl.mem st.used x) then (claim st x; x)
  else
    let rec go k = let n = x ^ "%" ^ string_of_int k in if Hashtbl.mem st.used n then go (k + 1) else n in
    let n = go 2 in
    claim st n;
    n

let st_defs st = List.sort compare (Hashtbl.fold (fun k v acc -> (k, v) :: acc) st.shown_as [])
let st_srcs st = List.sort compare (Hashtbl.fold (fun k v acc -> (k, v) :: acc) st.srcs [])

let fresh_tmp st =
  st.counter <- st.counter + 1;
  let n = "%" ^ string_of_int st.counter in
  claim st n;
  n

let measure_module m = match List.rev (String.split_on_char '.' m) with _ :: r -> List.rev r | [] -> []

(* A transparent record measure unfolds only inside the module that defines it (06 §7.5). *)
let local_measure mp = function
  | Eq (Measure (m, _, _), _) | Iff (Holds (Measure (m, _, _)), _) -> is_prefix (measure_module m) mp
  | _ -> true

let prelude_lengths = [ "len"; "alen"; "slen" ]

(* The measures a formula applies. *)
let measures_of p =
  let acc = ref [] in
  let rec term t =
    match t with
    | Measure (m, _, args) -> acc := m :: !acc; List.iter term args
    | Num _ | Var _ -> ()
    | Add (a, b) | Sub (a, b) | MulU (a, b) | MulW (a, b) | DivU (a, b) | RemU (a, b) -> term a; term b
    | Neg a | Scale (_, a) | Div (a, _) | Mod (a, _) | Field (a, _, _) -> term a
    | Ite (c, a, b) -> prop c; term a; term b
    | Prop p -> prop p
  and prop p =
    match p with
    | True | False -> ()
    | Holds t | In_range t -> term t
    | Not a -> prop a
    | And ps | Or ps -> List.iter prop ps
    | Imp (a, b) | Iff (a, b) -> prop a; prop b
    | PIte (c, a, b) -> prop c; prop a; prop b
    | Eq (a, b) | Lt (a, b) | Le (a, b) | Gt (a, b) | Ge (a, b) -> term a; term b
  in
  prop p;
  !acc

(* An abstract measure (declared in a signature, 06 §7.5) is uninterpreted outside its module: a
   fact derived from its definition (constructor equations, non-negativity) is dropped there. *)
let reveal ctx mp facts =
  if ctx.abstract = [] then facts
  else
    List.filter
      (fun p -> not (List.exists (fun m -> List.mem m ctx.abstract && not (is_prefix (measure_module m) mp)) (measures_of p)))
      facts

let inv_origin i = Printf.sprintf "invariant on `%s`" i.ishown

(* An invariant as a refinement: [{%invK : T | p}], its binder the marker [%invK] (no written name can be
   one), so that an obligation made from it is known as the invariant's ({!inv_of}) wherever the refined
   type is checked. *)
let inv_marker i = "%inv" ^ string_of_int i.ik

let inv_of ctx b = List.find_opt (fun i -> inv_marker i = b) ctx.invs

let marked_pred i =
  let rec go (s : Sexp.t) =
    match s.node with
    | Atom (Ident, x) when x = i.ibinder -> { s with node = Atom (Ident, inv_marker i) }
    | List (b, xs) -> { s with node = List (b, List.map go xs) }
    | _ -> s
  in
  go i.ipred

(* The written type [t] with every occurrence of an invariant's type refined by it (the positions
   a refinement check reaches: tuples, results and the covariant parameters of type constructors;
   not through aliases, arrows or parameters that are not covariant, which {!check_sig} rejects),
   read in module [mp]. *)
let rec with_invs ctx ~mp invs (t : Ast.ty) : Ast.ty =
  if invs = [] then t
  else
    let go = with_invs ctx ~mp invs in
    let covariant p n k =
      let vs =
        let path = match find_type ctx mp p n with Some { tmp; _ } -> { Ty.modpath = tmp; name = n } | None -> { Ty.modpath = p; name = n } in
        Variance.of_type (Lazy.force ctx.variance) path
      in
      match List.nth_opt vs k with Some Variance.Co -> true | _ -> false
    in
    match t with
    | TRefine (v, b, p) -> TRefine (v, go b, p)
    | _ ->
        let inner =
          match t with
          | TName (p, n, a) -> Ast.TName (p, n, List.mapi (fun k x -> if covariant p n k then go x else x) a)
          | TTuple ts -> TTuple (List.map go ts)
          | TResult (x, RowType e) -> TResult (go x, RowType (go e))
          | TResult (x, Row r) -> TResult (go x, Row r)
          | TSendable x -> TSendable (go x)
          | _ -> t
        in
        let st = strip t in
        List.fold_left (fun acc i -> if st = i.iwty then Ast.TRefine (inv_marker i, acc, marked_pred i) else acc) inner invs

(* The obligation's origin and code for a predicate of a refined type: the invariant's, for a
   marked one. *)
let origin_of ctx (b, _, _) ~origin ~code = match inv_of ctx b with Some i -> (inv_origin i, "refine/violated") | None -> (origin, code)

(* The invariant [i] of the value [t] (of sort [s]). *)
let inv_fact ctx i (t : term) s =
  match Pred.parse { (scope ctx i.imod) with binders = [ (i.ibinder, s) ] } i.ipred with
  | Ok p -> Some (subst [ (i.ibinder, t) ] p)
  | Error _ -> None

(* The invariants a value of sort [s] satisfies when it reaches module [mp] from outside the
   invariant's module (06 §7.5: assumed for clients). *)
let client_invs ctx mp (t : term) s =
  List.filter_map (fun i -> if i.isort = s && not (is_prefix i.imod mp) then inv_fact ctx i t s else None) ctx.invs

(* The implicit facts at a binder (06 §2.2, §3.1, §3.2), and the signature invariants of 06 §7.5
   outside their module. *)
let implicit st env (t : term) s =
  let lift = st.ctx.lift in
  let auto = reveal st.ctx env.mp (Lift.auto_measures lift t s) in
  let bounded =
    List.filter_map
      (function Ge ((Measure (m, Int, _) as l), Num 0) when List.mem m prelude_lengths -> Some (In_range l) | _ -> None)
      auto
  in
  (if s = Int then [ In_range t ] else [])
  @ auto @ bounded
  @ List.filter (local_measure env.mp) (Lift.transparent_eqs lift t s)
  @ client_invs st.ctx env.mp t s

let bind st env ~name ~shown ~(ty : Ty.t) ~sort ?(facts = []) ~source ?span ?ast ?asub ~user () =
  st.decls <- (name, sort) :: st.decls;
  if not (String.contains shown '%') then Hashtbl.replace st.names name shown;
  let b = { name; shown; ty = Ty.to_string ty; sort; refinement = conj facts; source; span; user } in
  let env =
    { env with binders = b :: env.binders; asts = (match ast with Some a -> (name, a) :: env.asts | None -> env.asts);
      asubs = (match (ast, asub) with Some _, Some s -> (name, s) :: env.asubs | _ -> env.asubs) }
  in
  List.fold_left add_hyp env (implicit st env (Var name) sort @ facts)

(* A binder for the value of [e]: the [let] name it is bound to ([hint]), else a fresh [%k]. *)
let result st env (e : Tast.expr) ?hint ?(facts = fun _ -> []) ~source ?ast ?asub () =
  let s = sort_of e.ty in
  let name, shown, user =
    match hint with
    | Some h ->
        let n = fresh_logic st h in
        st.hinted <- Some n;
        (n, h, true)
    | None ->
        let n = fresh_tmp st in
        (n, n, false)
  in
  let fs = facts (Var name) in
  if not user then (
    if e.loc <> Loc.dummy then Hashtbl.replace st.srcs name e.loc;
    List.iter
      (function
        (* a program product reads as its source text [( * x y)], not as the internal [mulw] *)
        | Eq (Var x, MulW _) when x = name -> ()
        | Eq (Var x, t) | PIte (In_range t, Eq (Var x, _), True) when x = name -> if not (Hashtbl.mem st.shown_as name) then Hashtbl.replace st.shown_as name t
        | _ -> ())
      fs);
  let env = bind st env ~name ~shown ~ty:e.ty ~sort:s ~facts:fs ~source ~span:e.loc ?ast ?asub ~user () in
  (env, of_var name s)

let opaque st =
  st.lazy_id <- st.lazy_id + 1;
  Opaque_local st.lazy_id

let parse st ?(quiet = false) ~mp ~binders sexp =
  match Pred.parse { (scope st.ctx mp) with binders } (resolve_atoms st.ctx ~binders sexp) with
  | Ok p -> Some p
  | Error d ->
      if not quiet then report st.ctx d;
      None

(* [(b, p, mp)] instantiated for the value [t] (of sort [s]), the other binders [scope] given [sub]. *)
let inst st ?quiet ~scope ~sub (t : term) s (b, p, mp) =
  Option.map (subst ((b, t) :: sub)) (parse st ?quiet ~mp ~binders:((b, s) :: scope) p)

(* The measures Q may apply at sort [s] (06 §4.3): the declared and prelude measures in scope,
   by their solver names, with their result sorts; not the [is-C] tags nor the transparent prelude
   spellings ([List.length] is [len]). *)
let measures_at ctx mp s =
  let sc = scope ctx mp in
  List.fold_left
    (fun acc (w, f) ->
      if String.length w > 3 && String.sub w 0 3 = "is-" || List.mem w [ "List.length"; "Array.length"; "Iarray.length"; "String.length" ] then acc
      else
        match f [ s ] with
        | Some ((Int | Bool) as r) -> let m = sc.canon w in if List.mem_assoc m acc then acc else acc @ [ (m, r) ]
        | _ -> acc)
    [] sc.measures

(* A new κ refining [binder] (of [sort]) at [site]: its scope is the program binders in scope there,
   in declaration order; [formals] are the further binders it is over (a lambda's parameters, for its
   result). Its clauses are added by [kclause]. *)
let kplace st env ~binder ~sort ?(formals = []) site =
  let kvar = "κ" ^ string_of_int (List.length st.ks + 1) in
  let kscope = List.rev_map (fun b -> (b.name, b.sort)) (List.filter (fun b -> b.user && b.name <> binder) env.binders) in
  let kscope = kscope @ List.filter (fun f -> not (List.mem f kscope)) formals in
  st.ks <-
    { kvar; kbinder = binder; ksort = sort; kformals = formals; khyps = List.rev env.hyps; ksite = site; kscope;
      kmeasures = measures_at st.ctx env.mp sort; ktemplates = []; kclauses = []; kdecls = [] }
    :: st.ks;
  kvar

(* The value binder of a κ that refines no program binder (a result): unique, never declared. *)
let kformal st = "%v" ^ string_of_int (List.length st.ks + 1)

(* A Horn clause [hyps ⇒ κ(head)]; [None]: a value nothing is known of flows into κ. *)
let kclause st kvar ~hyps ?(cfacts = []) head = st.kcl <- (kvar, { chyps = hyps; chead = head; cfacts }) :: st.kcl

(* The binder [x] (already bound) is refined by κ: a hypothesis, and part of its shown refinement. *)
let krefine env x p =
  let binders = List.map (fun b -> if b.name = x then { b with refinement = conj (List.filter (( <> ) True) [ b.refinement; p ]) } else b) env.binders in
  add_hyp { env with binders } p

(* ---------- signature atoms (06 §4.3) ---------- *)

let rec atoms_of p =
  match p with
  | True | False | In_range _ -> []
  | And ps | Or ps -> List.concat_map atoms_of ps
  | Imp (a, b) | Iff (a, b) -> atoms_of a @ atoms_of b
  | PIte (c, a, b) -> atoms_of c @ atoms_of a @ atoms_of b
  | Not ((Eq _ | Holds _) as a) -> [ Not a ]
  | Not a -> atoms_of a
  | Eq _ | Lt _ | Le _ | Gt _ | Ge _ | Holds _ -> [ p ]

let vars_of p =
  let acc = ref [] in
  let add x = if not (List.mem x !acc) then acc := x :: !acc in
  let rec term t =
    match t with
    | Num _ -> ()
    | Var x -> add x
    | Add (a, b) | Sub (a, b) | MulU (a, b) | MulW (a, b) | DivU (a, b) | RemU (a, b) -> term a; term b
    | Neg a | Scale (_, a) | Div (a, _) | Mod (a, _) | Field (a, _, _) -> term a
    | Measure (_, _, args) -> List.iter term args
    | Ite (c, a, b) -> prop c; term a; term b
    | Prop p -> prop p
  and prop p =
    match p with
    | True | False -> ()
    | Holds t | In_range t -> term t
    | Not a -> prop a
    | And ps | Or ps -> List.iter prop ps
    | Imp (a, b) | Iff (a, b) -> prop a; prop b
    | PIte (c, a, b) -> prop c; prop a; prop b
    | Eq (a, b) | Lt (a, b) | Le (a, b) | Gt (a, b) | Ge (a, b) -> term a; term b
  in
  prop p;
  List.rev !acc

let template binders value atom =
  let fv = vars_of atom in
  if fv = [] || not (List.for_all (fun x -> List.mem_assoc x binders) fv) then None
  else
    Some
      { tprop = atom; tvars = List.map (fun x -> (x, List.assoc x binders)) fv;
        tvalue = (match value with Some b when List.mem b fv -> Some b | _ -> None) }

(* The atoms of a signature as templates: each refinement's atoms over its binder (the value) and
   the named parameters; the requires atoms over the parameters; the ensures atoms over [result]. *)
let sig_templates st ~mp ~(params : (string option * Ast.ty * sort) list) ~ret:(rty, rs) ~requires ~ensures =
  let scope = List.filter_map (fun (n, _, s) -> Option.map (fun n -> (n, s)) n) params in
  let of_pred binders value (p, pmp) =
    match parse st ~quiet:true ~mp:pmp ~binders p with Some q -> List.filter_map (template binders value) (atoms_of q) | None -> []
  in
  let refs t s = List.concat_map (fun (b, p, pmp) -> of_pred ((b, s) :: scope) (Some b) (p, pmp)) (preds_of st.ctx ~mp t) in
  List.concat_map (fun (_, t, s) -> refs t s) params
  @ refs rty rs
  @ List.concat_map (fun r -> of_pred scope None (r, mp)) requires
  @ List.concat_map (fun en -> of_pred (("result", rs) :: scope) (Some "result") (en, mp)) ensures

let parse_term st ~mp ~binders sexp =
  match parse st ~mp ~binders (slist [ ident ">="; sexp; atom Int "0" ]) with Some (Ge (t, Num 0)) -> Some t | _ -> None

(* Every immutable field read [(. r f)] in a formula (nested reads included), in order. *)
let field_reads props =
  let acc = ref [] in
  let rec term t =
    match t with
    | Field (r, _, _) -> term r; if not (List.mem t !acc) then acc := t :: !acc
    | Num _ | Var _ -> ()
    | Add (a, b) | Sub (a, b) | MulU (a, b) | MulW (a, b) | DivU (a, b) | RemU (a, b) -> term a; term b
    | Neg a | Scale (_, a) | Div (a, _) | Mod (a, _) -> term a
    | Measure (_, _, args) -> List.iter term args
    | Ite (c, a, b) -> prop c; term a; term b
    | Prop p -> prop p
  and prop p =
    match p with
    | True | False -> ()
    | Holds t | In_range t -> term t
    | Not a -> prop a
    | And ps | Or ps -> List.iter prop ps
    | Imp (a, b) | Iff (a, b) -> prop a; prop b
    | PIte (c, a, b) -> prop c; prop a; prop b
    | Eq (a, b) | Lt (a, b) | Le (a, b) | Gt (a, b) | Ge (a, b) -> term a; term b
  in
  List.iter prop props;
  List.rev !acc

(* The facts of a field read, as at a binder: in_range, measure non-negativity and the field's
   declared refinement (looked up by the record's sort). *)
let field_facts st (t : term) =
  match t with
  | Field (r, f, s) ->
      let decl =
        match term_sort st.decls r with
        | U name -> (
            let head = match String.index_opt name '<' with Some i -> String.sub name 0 i | None -> name in
            match Hashtbl.find_opt st.ctx.types (String.split_on_char '.' head) with
            | Some { tmp; decl = { tdef = Record fs; _ } } ->
                List.find_map (fun (fd : Ast.field) -> if fd.fname.name = f then Some (fd.fty, tmp) else None) fs
            | _ -> None)
        | _ -> None
        | exception Invalid_argument _ -> None
      in
      let preds = match decl with Some (a, mp) -> preds_of st.ctx ~mp a | None -> [] in
      (if s = Int then [ In_range t ] else [])
      @ Lift.auto_measures st.ctx.lift t s
      @ List.filter_map (inst st ~quiet:true ~scope:[] ~sub:[] t s) preds
  | _ -> []

(* An obligation [hyps ⊢ goal]; the facts of every field read in it are hypotheses too (a read in
   a parsed refinement or contract has no access site of its own). *)
let oblige st env ~span ~path ?site ~origin ~code ?expected ?actual goal =
  if goal <> True then (
    let hyps = List.rev env.hyps in
    let reads = field_reads (hyps @ [ goal ]) in
    let extra = List.concat_map (field_facts st) reads in
    let hyps = List.fold_left (fun acc h -> if List.mem h acc then acc else acc @ [ h ]) hyps extra in
    (* 06 §2.2: the ground links of every product that got a literal operand by substitution, wherever it
       sits (a result fact, a payload refinement, the goal): tautologies, so sound beside any obligation *)
    let hyps = List.fold_left (fun acc h -> if List.mem h acc then acc else acc @ [ h ]) hyps (literal_links (hyps @ [ goal ])) in
    st.obls <-
      {
        origin; span; path; hyps; goal; code;
        env_excerpt = List.rev (List.filter (fun b -> b.user) env.binders);
        decls = st.decls; expected; actual = Option.map actual_text actual; abinder = actual; budget = st.budget;
        defs = st_defs st;
        srcs = st_srcs st;
        names = List.sort compare (Hashtbl.fold (fun k v acc -> (k, v) :: acc) st.names []);
        site = Option.value site ~default:(span, path);
        cfacts = List.rev env.cfacts;
      }
      :: st.obls)

(* The facts of the field reads that [props] (Measax instances) introduce beyond [known] (the
   obligation's hypotheses and goal, whose reads {!oblige} already covered), as {!oblige} adds them,
   less those already in [known]. *)
let read_facts ctx ~decls ~known props =
  let seen = field_reads known in
  match List.filter (fun r -> not (List.mem r seen)) (field_reads props) with
  | [] -> []
  | reads ->
      let st = { (new_st_ ctx) with decls } in
      List.fold_left (fun acc h -> if List.mem h known || List.mem h props || List.mem h acc then acc else acc @ [ h ]) [] (List.concat_map (field_facts st) reads)

let lift ctx = ctx.lift
let abstract ctx = ctx.abstract

let expected_text (ty : Ty.t) = function
  | [] -> None
  | [ (b, p, _) ] -> Some (Printf.sprintf "{%s : %s | %s}" b (Ty.to_string ty) (Sexp.to_string p))
  | (b, _, _) :: _ as ps ->
      Some (Printf.sprintf "{%s : %s | (and %s)}" b (Ty.to_string ty) (String.concat " " (List.map (fun (_, p, _) -> Sexp.to_string p) ps)))

(* What is known of a value that is a binder: its refined type. *)
let actual env (t : term) = match t with Var x -> List.find_opt (fun b -> b.name = x) env.binders | _ -> None

let ast_of env = function Var x -> List.assoc_opt x env.asts | _ -> None
let asub_of env = function Var x -> List.assoc_opt x env.asubs | _ -> None

(* The facts of the branches, kept after the join guarded by their conditions. *)
let delta (before : env) (after : env) =
  let n = List.length after.hyps - List.length before.hyps in
  List.rev (List.filteri (fun i _ -> i < n) after.hyps)

let guard env branches =
  List.fold_left (fun env (c, before, after) -> match delta before after with [] -> env | d -> add_hyp env (Imp (c, conj d))) env branches

let ite pc va vb =
  match (va, vb) with
  | T (a, s), T (b, s') when s = s' -> T (Ite (pc, a, b), s)
  | P a, P b -> P (PIte (pc, a, b))
  | _ -> Opaque

let is_int (e : Tast.expr) = sort_of e.ty = Int

let has_abs s =
  let n = sort_name s and k = String.length "$abs" in
  let rec go i = i + k <= String.length n && (String.sub n i k = "$abs" || go (i + 1)) in
  go 0

(* The sort of a value's term, when it has one. *)
let value_sort = function T (_, s) -> Some s | P _ -> Some Bool | Opaque -> None

(* A value flowing to a position of sort [s]: Vc never equates or relates terms of different sorts.
   Inside a GADT arm a value of one sort may stand where another is expected (an arm body
   [n : int] for a match of type [a]); the position then gets a fresh unconstrained term (the value
   is forgotten: sound, it only loses facts). *)
let at_sort s v = match value_sort v with Some s' when s' <> s -> Opaque | _ -> v

let rec pat_vars : Tast.pat -> string list = function
  | PWild | PLit _ -> []
  | PVar x -> [ x ]
  | PCtor (_, ps, _, _, _) | PList ps | PTuple ps -> List.concat_map pat_vars ps
  | POr (p :: _) -> pat_vars p
  | POr [] -> []
  | PCons (a, b) -> pat_vars a @ pat_vars b
  | PRecord (fs, _) -> List.map (fun (_, v, _) -> v) fs
  | PAs (p, x) -> pat_vars p @ [ x ]

(* ---------- the walk ---------- *)

(* A signature shows its clients only the types it declares (06 §7.5): a val or fn as seen from
   module [env.mp]. *)
let val_view st env q =
  let boundary = match List.rev q with _ :: r -> List.rev r | [] -> [] in
  match Hashtbl.find_opt st.ctx.xvals q with
  | Some v when not (is_prefix boundary env.mp) -> Some v
  | _ -> Hashtbl.find_opt st.ctx.vals q

let fn_view st env q =
  match Hashtbl.find_opt st.ctx.exports q with
  | Some (m, sg) when not (is_prefix m env.mp) -> Some sg
  | _ -> Hashtbl.find_opt st.ctx.fns q

let rec go st env ?hint (e : Tast.expr) (sp : spec option) : env * value =
  let env, v =
    match Hashtbl.find_opt st.ctx.annots (e.loc, e.path) with
    | Some aty when (not (List.mem (e.loc, e.path) st.annotating)) && has_refinement st.ctx ~mp:env.mp aty -> annotated st env ?hint e aty sp
    | _ -> go_ st env ?hint e sp
  in
  (env, at_sort (sort_of e.ty) v)

(* [(: e T)] with a refined T: [e] is checked against T (origin "annotation", [refine/violated]), then
   its value has T. *)
and annotated st env ?hint (e : Tast.expr) aty sp =
  let key = (e.loc, e.path) in
  st.annotating <- key :: st.annotating;
  let locals = List.filter_map (fun (x, l) -> match l with L n -> Option.map (fun b -> (x, b.sort, n)) (List.find_opt (fun b -> b.name = n) env.binders) | Opaque_local _ -> None) env.names in
  let scope = List.map (fun (x, s, _) -> (x, s)) locals and sub = List.map (fun (x, _, n) -> (x, Var n)) locals in
  (* the annotation's program type: as written, its type variables the fn's locally abstract
     constants (as inference reads it) *)
  let vars = List.map (fun (n, p) -> (n, Ty.TCon (p, []))) st.abstracts in
  let asp = { ty = aty; tmp = env.mp; extra = []; scope; sub; origin = "annotation"; code = "refine/violated"; top = true; pty = None; vars } in
  let asp_ty () = spec_prog st ~vars ~mp:env.mp aty in
  (* [go_]: the value at its own sort (an annotation at another is handled below) *)
  let env, v = go_ st env e (Some asp) in
  st.annotating <- List.filter (fun k -> k <> key) st.annotating;
  match term_of v with
  | None -> (env, v)
  | Some _ when (match (asp_ty (), value_sort v) with Some t', Some vs -> sort_of t' <> vs | _ -> false) ->
      (* an annotation at another sort than the value's (checked over a fresh binder of its own
         sort by check_value): its value is a fresh binder of the annotation's sort with the
         annotation's facts, never related to the value *)
      let ty' = Option.get (asp_ty ()) in
      let s' = sort_of ty' in
      let facts x = List.filter_map (inst st ~quiet:true ~scope ~sub x s') (preds_of st.ctx ~mp:env.mp aty) in
      let w = fresh_tmp st in
      if e.loc <> Loc.dummy then Hashtbl.replace st.srcs w e.loc;
      let env = bind st env ~name:w ~shown:w ~ty:ty' ~sort:s' ~facts:(facts (Var w)) ~source:Inferred ~ast:(aty, env.mp) ~asub:{ ascope = scope; asub = sub } ~user:false () in
      let v' = of_var w s' in
      (match sp with Some sp -> check_value st env { e with ty = ty' } sp v' | None -> ());
      (env, v')
  | Some _ when value_sort v <> Some (sort_of e.ty) -> (env, Opaque)  (* across sorts: forgotten *)
  | Some t ->
      let s = sort_of e.ty in
      let facts x =
        (match x with Var n -> [ self_fact s n t ] | _ -> [])
        @ List.filter_map (inst st ~quiet:true ~scope ~sub x s) (preds_of st.ctx ~mp:env.mp aty)
      in
      let env, v' = result st env e ?hint ~facts ~source:Inferred ~ast:(aty, env.mp) ~asub:{ ascope = scope; asub = sub } () in
      (match sp with Some sp -> check_value st env e sp v' | None -> ());
      (env, v')

and go_ st env ?hint (e : Tast.expr) (sp : spec option) : env * value =
  match e.e with
  | Coerce (x, _) -> go st env ?hint x sp
  | RuntimeCheck (_, _, k) -> go st env ?hint k sp
  | If (c, a, b) ->
      let env, vc = go st env c None in
      let env, pc = as_prop st env c vc in
      let env_a = add_hyp env pc and env_b = add_hyp env (Not pc) in
      let ra, va = go st env_a a sp in
      let rb, vb = go st env_b b sp in
      (guard env [ (pc, env_a, ra); (Not pc, env_b, rb) ], ite pc va vb)
  | Do es ->
      let rec seq env = function
        | [] -> (env, Opaque)
        | [ x ] -> go st env ?hint x sp
        | x :: r -> seq (fst (go st env x None)) r
      in
      seq env es
  | Let (binds, body) -> go st (List.fold_left (let_bind st) env binds) body sp
  | Parallel { pool; binds; body } ->
      (* 07 §6: every branch is checked against the OUTER names (a branch cannot see another's
         name), keeping the facts and binders it adds; the names are bound for the body only *)
      let env, _ = go st env pool None in
      let outer = env.names in
      let env, named =
        List.fold_left
          (fun (env, named) (n, x) ->
            let env = let_bind st { env with names = outer } (Tast.PVar n, x) in
            ({ env with names = outer }, List.hd env.names :: named))
          (env, []) binds
      in
      go st { env with names = named @ outer } body sp
  | Unsafe (x, _) -> go st env ?hint x sp
  | LetQ { binds; body; _ } ->
      let env =
        List.fold_left
          (fun env (p, x, _) ->
            let env, vx = go st env x None in
            match Ty.repr x.ty with
            | TCon (c, pty :: _) ->
                (* the payload has the component type of what is known of [x] (06 §7.3, §7.7) *)
                let w = fresh_tmp st in
                let s = sort_of pty in
                let tx = term_of vx in
                let ctor = if c.name = "option" then "Some" else "Ok" in
                let comp = match Option.bind tx (ast_of env) with Some (a, amp) -> List.hd (components st.ctx ~mp:amp a ctor 1) | None -> None in
                let asub = Option.value (Option.bind tx (asub_of env)) ~default:no_asub in
                let facts =
                  match comp with
                  | Some (a, amp) -> List.filter_map (inst st ~quiet:true ~scope:asub.ascope ~sub:asub.asub (Var w) s) (preds_of st.ctx ~mp:amp a)
                  | None -> []
                in
                let env = bind st env ~name:w ~shown:w ~ty:pty ~sort:s ~facts ~source:Inferred ?ast:comp ~asub ~user:false () in
                bind_pat st env (Some (Var w)) pty p
            | _ -> opaque_pat st env p)
          env binds
      in
      go st env body sp
  | Letrec (fns, body) ->
      let env = { env with names = List.map (fun (n, _, _, _) -> (n, opaque st)) fns @ env.names } in
      List.iter (fun (_, ps, _, b) -> ignore (local_fn st env ~infer:false ps b)) fns;
      go st env body sp
  | Match (s, cls) -> (
      let env, vs = go st env s None in
      let ts = term_of vs in
      let negs = ref [] and nfacts = ref [] in
      let arms =
        List.map
          (fun (cl : Tast.clause) ->
            let env_c = List.fold_left add_hyp env !negs in
            let env_c = List.fold_left add_cfact env_c !nfacts in
            (if cl.guard = None then
               match ts with
               | Some t ->
                   negs := !negs @ not_matched st t s.ty cl.pat;
                   nfacts := !nfacts @ not_matched_facts t s.ty cl.pat
               | None -> ());
            let env_c = bind_pat st env_c ts s.ty cl.pat in
            let env_c =
              match cl.guard with None -> env_c | Some g -> let env_c, vg = go st env_c g None in let env_c, pg = as_prop st env_c g vg in add_hyp env_c pg
            in
            go st env_c cl.body sp)
          cls
      in
      match (arms, cls) with
      | [ (env_r, vr) ], [ { guard = None; _ } ] -> (env_r, vr)
      | _ ->
          let env, v = result st env e ?hint ~source:Inferred () in
          match term_of v with
          | Some (Var x) ->
              (* a join point (06 §4.3): each arm's value flows into κ *)
              let k = kplace st env ~binder:x ~sort:(sort_of e.ty) (e.loc, e.path) in
              List.iter
                (fun (env_r, vr) ->
                  if not (List.mem False env_r.hyps) then
                    kclause st k ~hyps:(List.rev env_r.hyps) ~cfacts:(List.rev env_r.cfacts) (Option.map (fun t -> [ t ]) (term_of (at_sort (sort_of e.ty) vr))))
                arms;
              (* the payload refinement of a joined option/result: when every arm is a failure
                 constructor or a value of one written type with one substitution, the join has that type, so a later
                 [let?] sees the payload refinement the successful arm carries. A [None] arm has no payload; an
                 [Error e] arm is skipped only if the joined type's error component carries no predicate *)
              let fail_ctor (cl : Tast.clause) = match cl.body.e with Ctor { ml = ("Error" | "None") as c; _ } -> Some c | _ -> None in
              let asts =
                List.concat
                  (List.map2
                     (fun (env_r, vr) cl ->
                       if List.mem False env_r.hyps then []
                       else match fail_ctor cl with
                         | Some c -> [ `Fail c ]
                         | None -> (
                             match Option.bind (term_of vr) (fun t -> Option.map (fun a -> (a, Option.value (asub_of env_r t) ~default:no_asub)) (ast_of env_r t)) with
                             | Some a -> [ `Val a ]
                             | None -> [ `Unknown ]))
                     arms cls)
              in
              let env = krefine env x (kapp k [ Var x ]) in
              let vals = List.filter_map (function `Val a -> Some a | _ -> None) asts in
              let env =
                match vals with
                | ((a, amp), sub) :: rest
                  when List.for_all (function `Unknown -> false | _ -> true) asts
                       && List.for_all (fun (a', s') -> a' = (a, amp) && s' = sub) rest
                       && List.for_all
                            (function
                              | `Fail "Error" -> (
                                  match split st.ctx ~mp:amp 0 a with
                                  | _, TResult (_, RowType e), smp -> not (has_refinement st.ctx ~mp:smp e)
                                  | _, TResult (_, Row cs), smp -> not (List.exists (fun (_, ts) -> List.exists (has_refinement st.ctx ~mp:smp) ts) cs)
                                  | _ -> false)
                              | _ -> true)
                            asts ->
                    { env with asts = (x, (a, amp)) :: env.asts; asubs = (x, sub) :: env.asubs }
                | _ -> env
              in
              (env, v)
          | _ -> (env, v))
  | Unreachable ->
      oblige st env ~span:e.loc ~path:e.path ~origin:"unreachable arm" ~code:"refine/unreachable" False;
      let env, v = result st env e ~source:Inferred () in
      (add_hyp env False, v)
  | Omit -> result st env e ~source:Inferred ()  (* no value: an omitted optional argument is only the option's None *)
  | Todo _ ->
      let env, v = result st env e ~source:Inferred () in
      (add_hyp env False, v)
  | _ -> leaf st env ?hint e sp

(* A [let] binding: a variable names the value (selfification when it is a term); a pattern is
   matched like a one-arm match. *)
and let_bind st env (pat, init) =
  match (pat : Tast.pat) with
  | PVar x -> (
      st.hinted <- None;
      let env', v = go st env ~hint:x init None in
      match (st.hinted, v) with
      | Some n, _ ->
          st.hinted <- None;
          { env' with names = (x, L n) :: env'.names }
      | None, Opaque -> { env' with names = (x, opaque st) :: env'.names }
      | None, v ->
          let s = sort_of init.ty in
          let n = fresh_logic st x in
          let t = Option.get (term_of v) in
          let self = if s = Bool then [ Iff (Holds (Var n), prop_of v) ] else if may_float st.ctx.defs init.ty then [] else [ Eq (Var n, t) ] in
          let env' =
            bind st env' ~name:n ~shown:x ~ty:init.ty ~sort:s ~facts:self ~source:Inferred ~span:init.loc
              ?ast:(ast_of env' t) ?asub:(asub_of env' t) ~user:true ()
          in
          { env' with names = (x, L n) :: env'.names })
  | p ->
      let env, v = go st env init None in
      bind_pat st env (term_of v) init.ty p

(* What a later arm knows when the pattern of an unguarded earlier arm did not match [t]: a
   constructor pattern with only variables and wildcards, or a literal. (The [[]] equations
   characterise [[]]: (= (len v) 0) holds of no other list; [is-C] of no other constructor.) *)
and not_matched st t ty (p : Tast.pat) =
  let simple ps = List.for_all (function Tast.PVar _ | PWild -> true | _ -> false) ps in
  let is_list = match Ty.repr ty with TCon ({ modpath = []; name = "list" }, _) -> true | _ -> false in
  let nil () = Lift.match_hyps st.ctx.lift ~scrutinee:t ~sort:(sort_of ty) ~ctor:"[]" ~args:[] in
  match p with
  | PLit (LInt k) when sort_of ty = Int -> [ Not (Eq (t, Num k)) ]
  | PLit (LBool b) when sort_of ty = Bool -> [ (if b then Not (holds t) else holds t) ]
  | (PList [] | PCtor ("[]", [], _, _, _)) when is_list -> ( match nil () with [] -> [] | eqs -> [ Not (conj eqs) ])
  | (PCons (a, b) | PCtor ("::", [ a; b ], _, _, _)) when is_list && simple [ a; b ] -> nil ()
  | PCtor (c, ps, _, _, _) when (not is_list) && simple ps ->
      let is_c = Holds (Measure ("is-" ^ base c, Bool, [ t ])) in
      let eqs = match ctor_arg_tys st.ctx ty (base c) with
        | Some tys when List.length tys = List.length ps ->
            Lift.match_hyps st.ctx.lift ~scrutinee:t ~sort:(sort_of ty) ~ctor:c ~args:(List.map (fun _ -> Num 0) tys)
        | _ -> [] in
      if List.mem is_c eqs then [ Not is_c ] else []
  | _ -> []

(* The constructor fact a later arm knows when an unguarded earlier arm did not match [t]: after
   [(:: h t)] (variables and wildcards), [t] is [[]]. *)
and not_matched_facts t ty (p : Tast.pat) =
  let simple ps = List.for_all (function Tast.PVar _ | PWild -> true | _ -> false) ps in
  let is_list = match Ty.repr ty with TCon ({ modpath = []; name = "list" }, _) -> true | _ -> false in
  match p with
  | (PCons (a, b) | PCtor ("::", [ a; b ], _, _, _)) when is_list && simple [ a; b ] -> [ { cf_v = t; cf_ctor = "[]"; cf_sort = sort_of ty; cf_args = [] } ]
  | _ -> []

and opaque_pat st env p = List.fold_left (fun env x -> { env with names = (x, opaque st) :: env.names }) env (pat_vars p)

(* A local function or lambda: its body's obligations, under the enclosing hypotheses. A lambda
   ([infer]) gets a κ per parameter (fed by its direct calls) and one for its result over the
   parameters (fed by its body); a [letrec] function's are [true] (06 §4.1). *)
and local_fn st env ?(infer = true) ps body =
  let site = (body.Tast.loc, body.path) in
  let env, kps =
    List.fold_left
      (fun (env, kps) (x, t) ->
        let n = fresh_logic st x in
        let s = sort_of t in
        let env = bind st env ~name:n ~shown:x ~ty:t ~sort:s ~source:Inferred ~user:true () in
        let env, kps = if infer then let k = kplace st env ~binder:n ~sort:s site in (krefine env n (kapp k [ Var n ]), kps @ [ (k, (n, s)) ]) else (env, kps) in
        ({ env with names = (x, L n) :: env.names }, kps))
      (env, []) ps
  in
  let env_b, vb = go st env body None in
  if not infer then None
  else
    let formals = List.map snd kps in
    let k = kplace st env ~binder:(kformal st) ~sort:(sort_of body.ty) ~formals site in
    if not (List.mem False env_b.hyps) then
      kclause st k ~hyps:(List.rev env_b.hyps) ~cfacts:(List.rev env_b.cfacts) (Option.map (fun t -> t :: List.map (fun (n, _) -> Var n) formals) (term_of (at_sort (sort_of body.ty) vb)));
    Some { lparams = List.map fst kps; lres = k }

(* A lambda whose value may reach unknown callers: any argument flows into its parameters. *)
and escape st (l : lam) = List.iter (fun k -> kclause st k ~hyps:[] None) l.lparams

and self_fact s n t = if s = Bool then Iff (Holds (Var n), holds t) else Eq (Var n, t)

(* Bind pattern [p] against the scrutinee [t] (of type [ty]): its variables, the arm's constructor
   equations ({!Lift.match_hyps}) and the refinements of the constructor's arguments. *)
and bind_pat st env (t : term option) (ty : Ty.t) (p : Tast.pat) : env =
  match (p, t) with
  | PWild, _ -> env
  | _, None -> opaque_pat st env p
  | PVar x, Some t ->
      let s = sort_of ty in
      let n = fresh_logic st x in
      let env = bind st env ~name:n ~shown:x ~ty ~sort:s ~facts:[ self_fact s n t ] ~source:Inferred ?ast:(ast_of env t) ?asub:(asub_of env t) ~user:true () in
      { env with names = (x, L n) :: env.names }
  | PAs (p, x), Some t' -> bind_pat st (bind_pat st env t ty (PVar x)) (Some t') ty p
  | PLit (LInt k), Some t when sort_of ty = Int -> add_hyp env (Eq (t, Num k))
  | PLit (LBool b), Some t when sort_of ty = Bool -> add_hyp env (if b then holds t else Not (holds t))
  | PLit _, _ -> env
  | PCtor (c, ps, _, _, _), Some t -> ctor_pat st env t ty (base c) ps
  | PCons (a, b), Some t -> ctor_pat st env t ty "::" [ a; b ]
  | PList [], Some t -> ctor_pat st env t ty "[]" []
  | PList (a :: rest), Some t -> ctor_pat st env t ty "::" [ a; PList rest ]
  | PTuple ps, Some (Var n) when (match (List.assoc_opt n env.tuples, Ty.repr ty) with Some ts, TTuple tys -> List.length ts = List.length ps && List.length tys = List.length ps | _ -> false) ->
      (* a tuple literal: each pattern binds against its component's own term (and written type) *)
      let terms = List.assoc n env.tuples in
      let tys = match Ty.repr ty with TTuple tys -> tys | _ -> [] in
      List.fold_left2 (fun env p (t, ty') -> bind_pat st env (Some t) ty' p) env ps (List.combine terms tys)
  | PTuple ps, Some t -> (
      match Ty.repr ty with
      | TTuple ts when List.length ts = List.length ps ->
          (* the scrutinee's written type gives each component its refinement (a tuple is
             immutable and covariant, 06 §7.6), as for a constructor's arguments *)
          let n = List.length ps in
          let asub = Option.value (asub_of env t) ~default:no_asub in
          let comps = match ast_of env t with Some (a, amp) -> components st.ctx ~mp:amp a "%tuple" n | None -> List.init n (fun _ -> None) in
          List.fold_left2
            (fun env (p, comp) ty' ->
              let s' = sort_of ty' in
              let facts x =
                match comp with
                | Some (a, amp) -> List.filter_map (inst st ~quiet:true ~scope:asub.ascope ~sub:asub.asub x s') (preds_of st.ctx ~mp:amp a)
                | None -> []
              in
              match (p : Tast.pat) with
              | PVar x ->
                  let m = fresh_logic st x in
                  let env = bind st env ~name:m ~shown:x ~ty:ty' ~sort:s' ~facts:(facts (Var m)) ~source:Inferred ?ast:comp ~asub ~user:true () in
                  { env with names = (x, L m) :: env.names }
              | _ ->
                  let m = fresh_tmp st in
                  let env = bind st env ~name:m ~shown:m ~ty:ty' ~sort:s' ~facts:(facts (Var m)) ~source:Inferred ?ast:comp ~asub ~user:false () in
                  bind_pat st env (Some (Var m)) ty' p)
            env (List.combine ps comps) ts
      | _ -> opaque_pat st env p)
  | PRecord (fs, _), Some t ->
      List.fold_left
        (fun env (f, x, mut) ->
          let fty = field_ty st.ctx ty f in
          match fty with
          | None -> { env with names = (x, opaque st) :: env.names }
          | Some fty ->
              let s = sort_of fty in
              let preds = match field_decl st.ctx ty f with Some (a, mp) -> preds_of st.ctx ~mp a | None -> [] in
              let n = fresh_logic st x in
              let facts =
                (if mut then [] else [ self_fact s n (Field (t, f, s)) ])
                @ List.filter_map (inst st ~quiet:true ~scope:[] ~sub:[] (Var n) s) preds
              in
              let env = bind st env ~name:n ~shown:x ~ty:fty ~sort:s ~facts ~source:Inferred ~user:true () in
              { env with names = (x, L n) :: env.names })
        env fs
  | POr _, Some _ -> opaque_pat st env p

and ctor_pat st env t ty c ps =
  match ctor_arg_tys st.ctx ty c with
  | Some tys when List.length tys = List.length ps ->
      (* the scrutinee's written type gives each argument its component type (06 §7.3: the
         instantiation of the constructor's type parameters is kept) *)
      let n = List.length ps in
      let asub = Option.value (asub_of env t) ~default:no_asub in
      let comps = match ast_of env t with Some (a, amp) -> components st.ctx ~mp:amp a c n | None -> List.init n (fun _ -> None) in
      let env, terms =
        List.fold_left2
          (fun (env, acc) (p, comp) ty' ->
            let s' = sort_of ty' in
            let facts x =
              match comp with
              | Some (a, amp) -> List.filter_map (inst st ~quiet:true ~scope:asub.ascope ~sub:asub.asub x s') (preds_of st.ctx ~mp:amp a)
              | None -> []
            in
            let n, shown, user, names =
              match (p : Tast.pat) with
              | PVar x -> let n = fresh_logic st x in (n, x, true, [ (x, L n) ])
              | _ -> let n = fresh_tmp st in (n, n, false, [])
            in
            let env = bind st env ~name:n ~shown ~ty:ty' ~sort:s' ~facts:(facts (Var n)) ~source:Inferred ?ast:comp ~asub ~user () in
            ({ env with names = names @ env.names }, acc @ [ Var n ]))
          (env, []) (List.combine ps comps) tys
      in
      let env = List.fold_left add_hyp env (reveal st.ctx env.mp (Lift.match_hyps st.ctx.lift ~scrutinee:t ~sort:(sort_of ty) ~ctor:c ~args:terms)) in
      let env = add_cfact env { cf_v = t; cf_ctor = c; cf_sort = sort_of ty; cf_args = terms } in
      (* refined constructor arguments are assumed in the arm (06 §7.1) *)
      let env =
        match ctor_decl_args st.ctx ty c with
        | Some decl when List.length decl = List.length terms ->
            List.fold_left2
              (fun env (a, mp) (x, ty') ->
                List.fold_left add_hyp env (List.filter_map (inst st ~quiet:true ~scope:[] ~sub:[] x (sort_of ty')) (preds_of st.ctx ~mp a)))
              env decl (List.combine terms tys)
        | _ -> env
      in
      List.fold_left2
        (fun env p (x, ty') -> match (p : Tast.pat) with PVar _ | PWild -> env | _ -> bind_pat st env (Some x) ty' p)
        env ps (List.combine terms tys)
  | _ -> opaque_pat st env (PCtor (c, ps, false, [], None))

and field_ty ctx (ty : Ty.t) f =
  match Ty.repr ty with
  | TCon (p, args) when not (Ty.is_abstract p) -> (
      match Tydefs.find ctx.defs (Ty.path_to_string p) with
      | Some { dparams; ddef = `Record fs; _ } when List.length dparams = List.length args ->
          List.find_map (fun (g, t, _) -> if g = f then Some (Ty.subst (List.combine dparams args) t) else None) fs
      | _ -> None)
  | _ -> None

and value_term st env (e : Tast.expr) v =
  match term_of v with
  | Some t -> (env, t)
  | None -> (
      let env, v = result st env e ~source:Inferred () in
      match term_of v with Some t -> (env, t) | None -> (env, Num 0))

and eval_term st env e = let env, v = go st env e None in value_term st env e v

(* The value against what is expected of it: its top-level refinements and [extra]; unless
   [structural] is false (a constructor whose components were checked in place), the refinements
   inside its type against those of its own written type ({!deep_sub}) whenever either carries one. *)
and check_value st env (e : Tast.expr) (sp : spec) ?(structural = true) ?(skip = []) v =
  let unit_ty = match Ty.repr e.ty with TCon ({ modpath = []; name = "unit" }, []) -> true | _ -> false in
  match term_of v with
  | None when unit_ty && (sp.extra <> [] || (sp.top && preds_of st.ctx ~mp:sp.tmp sp.ty <> [])) ->
      (* a unit value has no term: its ensures and the refinements of its type ([{u : unit | p}] as
         a result, a field, a payload or an element; none can tell units apart) are obliged of a
         fresh unit value under the hypotheses at the point *)
      let env, t = value_term st env e v in
      check_term st env e sp ~structural ~skip None t
  | None -> ()
  | Some t -> check_term st env e sp ~structural ~skip (value_sort v) t

and check_term st env (e : Tast.expr) (sp : spec) ~structural ~skip vsort t =
      let env, t, s = at_spec_sort st env e ?vsort sp t in
      let preds = (if sp.top then preds_of st.ctx ~mp:sp.tmp sp.ty else []) @ sp.extra in
      let own = List.filter (fun (b, _, _) -> inv_of st.ctx b = None) preds in
      let expected = expected_text e.ty own in
      List.iter
        (fun ((b, _, _) as pr) ->
          match inst st ~scope:sp.scope ~sub:sp.sub t s pr with
          | Some goal ->
              let origin, code = origin_of st.ctx pr ~origin:sp.origin ~code:sp.code in
              let expected =
                match inv_of st.ctx b with Some i -> Some (Printf.sprintf "{%s : %s | %s}" i.ibinder i.ishown i.itext) | None -> expected
              in
              oblige st env ~span:e.loc ~path:e.path ~origin ~code ?expected ?actual:(actual env t) goal
          | None -> ())
        preds;
      if sp.top && refined_arrow st.ctx ~mp:sp.tmp sp.ty then arrow_flow st env e (Some t) ~expected:(sp.ty, sp.tmp) ~origin:sp.origin ~code:sp.code;
      let actual = ast_of env t in
      if structural && (deep st.ctx ~mp:sp.tmp sp.ty || match actual with Some (a, amp) -> deep st.ctx ~mp:amp a | None -> false)
      then deep_sub st env ~value:t ?asub:(asub_of env t) ~skip ~actual ~expected:(sp.ty, sp.tmp) ~ty:e.ty e sp

(* The value [t] of [e] against its spec: the spec's sort is its program type at the position
   ({!spec_prog}: the fn's locally abstract constants or the callee's instantiation substituted, the
   whole type), never the written text alone and never the value's. When that sort differs from the
   value's (inside a GADT arm, [y : a] where [a = int] holds, against an [int] spec; [[1 2] : (list int)]
   against a [(list a)] result), the spec is instantiated over a fresh binder of its sort, known to be
   nothing: no fact relates it to [t]. *)
and at_spec_sort st env (e : Tast.expr) ?vsort (sp : spec) t =
  let env, t, ty = at_spec_ty st env e ?vsort ?pty:sp.pty ~vars:sp.vars ~mp:sp.tmp sp.ty t in
  (env, t, match ty with Some ty -> sort_of ty | None -> Option.value vsort ~default:(sort_of e.ty))

(* The spec's program type: [pty] when the position's is known, else the written type's under [vars]. *)
and spec_prog st ?pty ?(vars = []) ~mp (wt : Ast.ty) = match pty with Some t -> Some t | None -> spec_ty st ~vars ~mp wt

(* Sorts that differ where a value meets a spec: an int or bool one, or one over a locally abstract
   type (a difference between other sorts, an open row against a closed one, is representational). *)
and cross s' s = s' <> s && (s' = Int || s' = Bool || has_abs s || has_abs s')

(* As {!at_spec_sort}, for the written type [wt] (in [mp]): the term and the program type it is
   known at (the spec's when a fresh binder stands for the value). *)
and at_spec_ty st env (e : Tast.expr) ?vsort ?pty ?vars ~mp (wt : Ast.ty) t =
  (* the term's own sort: a variable's is its binder's, which may differ from [e.ty]'s in a GADT arm *)
  let s = Option.value vsort ~default:(sort_of e.ty) in
  match spec_prog st ?pty ?vars ~mp wt with
  | Some ty' when cross (sort_of ty') s ->
      let w = fresh_tmp st in
      if e.loc <> Loc.dummy then Hashtbl.replace st.srcs w e.loc;
      (bind st env ~name:w ~shown:w ~ty:ty' ~sort:(sort_of ty') ~source:Inferred ~user:false (), Var w, Some ty')
  | _ -> (env, t, if vsort = None || vsort = Some (sort_of e.ty) then Some e.ty else None)

(* The program types of the written type [wt]'s type variables, read off the program type [t] at
   the same position (a variable [t] leaves unresolved is not bound). *)
and vars_at st ~mp (wt : Ast.ty) (t : Ty.t) : (string * Ty.t) list =
  let rec closed (t : Ty.t) =
    match Ty.repr t with
    | TVar _ -> false
    | TCon (_, ts) | TTuple ts -> List.for_all closed ts
    | TArrow (_, a, r) -> closed a && closed r
    | TRow _ -> true
  in
  let rec go depth mp (wt : Ast.ty) (t : Ty.t) =
    let _, wt, mp = split st.ctx ~mp 0 wt in
    if depth > 16 then []
    else
      match (wt, Ty.repr t) with
      | (TVar v | TName ([], v, [])), _ when find_type st.ctx mp [] v = None && not (List.mem v [ "int"; "bool"; "string"; "char"; "unit"; "float" ]) ->
          if closed t then [ (v, t) ] else []
      | TName (_, _, ws), TCon (_, ts) when List.compare_lengths ws ts = 0 -> List.concat (List.map2 (go (depth + 1) mp) ws ts)
      | TTuple ws, TTuple ts when List.compare_lengths ws ts = 0 -> List.concat (List.map2 (go (depth + 1) mp) ws ts)
      | _ -> []
  in
  go 0 mp wt t

(* The program type of a written type's values when it can be read off (int, bool, a declared or
   prelude type over such; aliases expanded; a type variable through [vars]). *)
and spec_ty st ?(vars = []) ~mp (t : Ast.ty) : Ty.t option =
  let rec ty_of depth mp (t : Ast.ty) : Ty.t option =
    let _, t, mp = split st.ctx ~mp 0 t in
    let all ts = let r = List.map (ty_of (depth + 1) mp) ts in if List.exists Option.is_none r then None else Some (List.map Option.get r) in
    if depth > 16 then None
    else
      match t with
      | TName ([], (("int" | "bool" | "string" | "char" | "unit" | "float") as n), []) -> Some (Ty.prim n)
      | (TVar v | TName ([], v, [])) when find_type st.ctx mp [] v = None && List.mem_assoc v vars -> Some (List.assoc v vars)
      | TName (path, n, args) -> (
          match all args with
          | None -> None
          | Some args -> (
              match find_type st.ctx mp path n with
              | Some { decl = { tdef = Alias _; _ }; _ } -> None  (* split expands an alias it can; one it cannot is unknown *)
              | Some { tmp; _ } -> Some (Ty.TCon ({ modpath = tmp; name = n }, args))
              | None when path = [] && List.mem n [ "list"; "option"; "array"; "ref" ] -> Some (Ty.TCon ({ modpath = []; name = n }, args))
              | None -> None))
      | TTuple ts -> Option.map (fun ts -> Ty.TTuple ts) (all ts)
      | _ -> None
  in
  ty_of 0 mp t

(* A division operand as an int term: one of another sort is a fresh int, known to be nothing. *)
and int_operand st env (a : Tast.expr) t =
  if sort_of a.ty = Int then (env, t)
  else
    let w = fresh_tmp st in
    (bind st env ~name:w ~shown:w ~ty:a.ty ~sort:Int ~source:Inferred ~user:false (), Var w)

(* The variance of each parameter of a structural type (Variance table; a missing entry is Inv). *)
and variances st (s : Ast.ty) smp n =
  let vs =
    match s with
    | TResult _ | TTuple _ -> List.init n (fun _ -> Variance.Co)
    | TName (path, name, _) ->
        let p = match find_type st.ctx smp path name with Some { tmp; _ } -> { Ty.modpath = tmp; name } | None -> { Ty.modpath = path; name } in
        Variance.of_type (Lazy.force st.ctx.variance) p
    | _ -> []
  in
  List.init n (fun i -> match List.nth_opt vs i with Some v -> v | None -> Variance.Inv)

(* Refinement subtyping inside a type: at each refined position the actual type's refinements must imply
   the expected ones, and, at an invariant position (a cell's contents, a mutable field, an abstract or
   invariant user type), also the converse. A record value of a user record type is checked field by
   field instead at its covariant positions: every immutable field whose declared type mentions a
   parameter must have the expected field type. *)
and deep_sub st env ?value ?(asub = no_asub) ?(inv = false) ?(where = "") ?(skip = []) ~actual ~expected:(ety, emp) ~ty (at : Tast.expr) sp =
  let _, es, esmp = split st.ctx ~mp:emp 0 ety in
  (* which component a position is, for the origin: "an element of the Some value" *)
  let within d = if where = "" then d else d ^ " of " ^ where in
  let desc k =
    within
      (match es with
      | TName ([], ("list" | "array" | "iarray"), _) -> "an element"
      | TName ([], "option", _) -> "the Some value"
      | TName ([], "ref", _) -> "the contents"
      | TResult _ -> if k = 0 then "the Ok value" else "the Error value"
      | TName (_, n, _) when n <> "" -> Printf.sprintf "type argument %d of `%s`" (k + 1) n
      | _ -> Printf.sprintf "component %d" (k + 1))
  in
  let same =
    match actual with
    | Some (a, amp) -> ( match split st.ctx ~mp:amp 0 a with _, s, smp when same_head s es -> Some (s, smp) | _ -> None)
    | None -> None
  in
  (* one position: a value [term] (else a fresh one) of type [tyj], expected [ej], actual [aj] *)
  let position ~inv ~term ~here ej aj tyj =
    let sp0 = sp in
    let sp = { sp with origin = sp.origin ^ ": " ^ here } in
    let arrow (t, m) = refined_arrow st.ctx ~mp:m t in
    if arrow ej || (inv && match aj with Some a -> arrow a | None -> false) then
      (* a function value inside the type: refined subtyping of the arrows, both
         ways at an invariant position *)
      match aj with
      | Some (a, amp) when is_arrow st.ctx ~mp:amp a ->
          if arrow ej then arrow_typed st env ~ty:tyj ~actual:(a, amp) ~expected:ej ~at ~origin:sp.origin ~code:sp.code;
          if inv && arrow (a, amp) then arrow_typed st env ~ty:tyj ~actual:ej ~expected:(a, amp) ~at ~origin:sp.origin ~code:sp.code
      | _ -> opaque_fn st env at ~expected:ej
    else
    let s = sort_of tyj in
    let epreds = preds_of st.ctx ~mp:(snd ej) (fst ej) in
    let apreds = match aj with Some (a, amp) -> preds_of st.ctx ~mp:amp a | None -> [] in
    let env, t =
      match term with
      | Some t -> (env, t)
      | None when epreds <> [] || (inv && apreds <> []) ->
          let w = fresh_tmp st in
          (match epreds @ apreds with (b, _, _) :: _ when not (String.contains b '%') -> Hashtbl.replace st.shown_as w (Var b) | _ -> Hashtbl.replace st.shown_as w (Var "v"));
          (bind st env ~name:w ~shown:w ~ty:tyj ~sort:s ~source:Inferred ~user:false (), Var w)
      | None -> (env, Num 0)
    in
    let one ~have ~have_scope ~want ~want_scope =
      if want <> [] then (
        let envw = List.fold_left add_hyp env (List.filter_map (have_scope t s) have) in
        List.iter
          (fun pr ->
            let goal = match want_scope t s pr with Some g -> g | None -> False in
            let origin, code = origin_of st.ctx pr ~origin:sp.origin ~code:sp.code in
            oblige st envw ~span:at.loc ~path:at.path ~origin ~code goal)
          want)
    in
    let expected_inst t s pr = inst st ~scope:sp.scope ~sub:sp.sub t s pr in
    let actual_inst t s pr = inst st ~quiet:true ~scope:asub.ascope ~sub:asub.asub t s pr in
    one ~have:apreds ~have_scope:actual_inst ~want:epreds ~want_scope:expected_inst;
    if inv then one ~have:epreds ~have_scope:expected_inst ~want:apreds ~want_scope:actual_inst;
    deep_sub st env ?value:term ~asub ~inv ~where:here ~actual:aj ~expected:ej ~ty:tyj at sp0
  in
  let fieldwise =
    match (value, es) with
    | Some t, TName (path, name, args) -> (
        match find_type st.ctx esmp path name with
        | Some { tmp; decl = { tdef = Record fs; tparams; _ } } when List.length tparams = List.length args ->
            let sub_a = match same with Some (TName (_, _, aargs), _) when List.length aargs = List.length tparams -> Some (List.combine tparams aargs) | _ -> None in
            List.iter
              (fun (fd : Ast.field) ->
                if (not fd.fmutable) && mentions tparams fd.fty then
                  match field_ty st.ctx ty fd.fname.name with
                  | Some fty ->
                      let ej = (subst_ast (List.combine tparams args) fd.fty, tmp) in
                      let aj = Option.map (fun sa -> (subst_ast sa fd.fty, tmp)) sub_a in
                      position ~inv ~term:(Some (Field (t, fd.fname.name, sort_of fty))) ~here:(within (Printf.sprintf "field `%s`" fd.fname.name)) ej aj fty
                  | None -> ())
              fs;
            true
        | _ -> false)
    | _ -> false
  in
  let eps = positions es in
  let aps = match same with Some (s, smp) -> List.map (fun x -> Some (x, smp)) (positions s) | None -> List.map (fun _ -> None) eps in
  let tys = match Ty.repr ty with TCon (_, a) -> a | TTuple ts -> ts | _ -> [] in
  let vs = variances st es esmp (List.length eps) in
  let rec zip4 a b c d = match (a, b, c, d) with x :: a, y :: b, z :: c, w :: d -> (x, y, z, w) :: zip4 a b c d | _ -> [] in
  List.iteri
    (fun k (ej, aj, tyj, v) ->
      let inv = inv || v = Variance.Inv in
      if ((not fieldwise) || inv) && not (List.mem k skip) then position ~inv ~term:None ~here:(desc k) (ej, esmp) aj tyj)
    (zip4 eps aps tys vs)

and leaf st env ?hint (e : Tast.expr) sp =
  let finish (env, v) =
    (match sp with Some sp -> check_value st env e sp v | None -> ());
    (env, v)
  in
  match e.e with
  | Lit (LInt n) -> finish (env, T (Num n, Int))
  | Lit (LBool b) -> finish (env, P (if b then True else False))
  | Lit LUnit -> finish (env, Opaque)
  | Lit (LString s) ->
      finish (result st env e ?hint ~facts:(fun v -> [ Eq (Measure ("slen", Int, [ v ]), Num (String.length s)) ]) ~source:Inferred ())
  | Lit _ -> finish (result st env e ?hint ~source:Inferred ())
  | Var _ -> finish (var st env ?hint e)
  | App ({ e = Var { ml = "::"; path = []; _ }; _ }, ([ _; _ ] as args)) when not (List.mem_assoc "::" env.names) -> ctor st env ?hint e "::" args sp
  | App (f, args) -> finish (app st env ?hint ?expect:(Option.map (fun (sp : spec) -> (sp.ty, sp.tmp)) sp) e f args)
  | Div (a, b) | Rem (a, b) -> finish (division st env ?hint e a b)
  | Ctor { ml; args; _ } -> ctor st env ?hint e (base ml) args sp
  | List es -> list_lit st env ?hint e es sp
  | Tuple es ->
      let comps = match sp with Some sp -> components st.ctx ~mp:sp.tmp sp.ty "%tuple" (List.length es) | None -> List.map (fun _ -> None) es in
      let env, terms =
        List.fold_left2
          (fun (env, acc) x c -> let env, v = go st env x (sub_spec sp c) in let env, t = value_term st env x v in (env, acc @ [ t ]))
          (env, []) es comps
      in
      let env, v = result st env e ?hint ~source:Inferred () in
      (* a pattern match on this binder sees the components themselves *)
      let env = match term_of v with Some (Var n) -> { env with tuples = (n, terms) :: env.tuples } | _ -> env in
      (match sp with Some sp -> check_value st env e sp ~structural:(List.for_all Option.is_none comps) v | None -> ());
      (env, v)
  | Record (fs, _) ->
      let env, vals = fields st env e.ty fs in
      finish (result st env e ?hint ~facts:(fun v -> Lift.record_construct st.ctx.lift ~v ~sort:(sort_of e.ty) vals) ~source:Inferred ())
  | Update (r, fs, _) ->
      let env, tr = eval_term st env r in
      let env, vals = fields st env e.ty fs in
      finish
        (result st env e ?hint ~facts:(fun v -> Lift.record_update st.ctx.lift ~v ~r:tr ~sort:(sort_of e.ty) vals) ~source:Inferred
           ?ast:(if update_keeps_type st e.ty (List.map fst fs) then ast_of env tr else None) ?asub:(asub_of env tr) ())
  | Field (r, f, mut, _) ->
      let env, tr = eval_term st env r in
      let s = sort_of e.ty in
      let preds = match field_decl st.ctx r.ty f with Some (a, mp) -> preds_of st.ctx ~mp a | None -> [] in
      if mut then
        (* a mutable field is an invariantly refined cell (06 §7.6): a read assumes its refinement *)
        finish (result st env e ?hint ~facts:(fun v -> List.filter_map (inst st ~quiet:true ~scope:[] ~sub:[] v s) preds) ~source:Inferred ())
      else
        let t = Field (tr, f, s) in
        let facts =
          (if s = Int then [ In_range t ] else [])
          @ Lift.auto_measures st.ctx.lift t s
          @ List.filter_map (inst st ~quiet:true ~scope:[] ~sub:[] t s) preds
        in
        finish (List.fold_left add_hyp env facts, of_term t s)
  | Lambda _ when (match sp with Some sp -> sp.top && refined_arrow st.ctx ~mp:sp.tmp sp.ty | None -> false) ->
      (* a lambda at a refined arrow type: its body is checked here under the target's parameter
         refinements for the target's result refinement, and it has that type *)
      let sp = Option.get sp in
      arrow_value st env ~code:sp.code e sp.ty sp.tmp ~origin:sp.origin;
      result st env e ?hint ~source:Inferred ~ast:(sp.ty, sp.tmp) ()
  | Lambda (ps, b) -> (
      let lam = local_fn st env ps b in
      let env, v = result st env e ?hint ~source:Inferred () in
      match (hint, lam, term_of v) with
      | Some _, Some l, Some (Var n) -> finish ({ env with lams = (n, l) :: env.lams }, v)
      | _, Some l, _ -> escape st l; finish (env, v)
      | _ -> finish (env, v))
  | Set (r, x) ->
      let env, tr = eval_term st env r in
      let env, tx = eval_term st env x in
      (match ast_of env tr with
      | Some (a, amp) -> (
          match split st.ctx ~mp:amp 0 a with
          | _, TName ([], "ref", [ c ]), cmp ->
              let name = match r.e with Var { ml; _ } -> ml | _ -> "the reference" in
              check_value st env x
                { ty = c; tmp = cmp; extra = []; scope = []; sub = []; top = true; code = "refine/violated";
                  (* the contents at the reference's program type *)
                  pty = (match Ty.repr r.ty with TCon ({ name = "ref"; _ }, [ c ]) -> Some c | _ -> None); vars = [];
                  origin = Printf.sprintf "write to `%s`" name }
                (of_term tx (sort_of x.ty))
          | _ -> ())
      | None -> ());
      finish (env, Opaque)
  | SetField (r, f, x, _) ->
      let env, _ = eval_term st env r in
      let fsp = field_spec st r.ty f in
      let env, _ = go st env x fsp in
      finish (env, Opaque)
  | Deref r ->
      let env, tr = eval_term st env r in
      let facts =
        match ast_of env tr with
        | Some (a, amp) -> (
            match split st.ctx ~mp:amp 0 a with
            | _, TName ([], "ref", [ c ]), cmp ->
                fun v -> List.filter_map (inst st ~quiet:true ~scope:[] ~sub:[] v (sort_of e.ty)) (preds_of st.ctx ~mp:cmp c)
            | _ -> fun _ -> [])
        | None -> fun _ -> []
      in
      finish (result st env e ?hint ~facts ~source:Inferred ())
  | Ref x -> (
      (* a new cell: its contents are checked against the expected contents
         refinement, and the cell then has the expected type (invariance is about aliasing an
         existing cell, and this one has no alias yet) *)
      match Option.map (fun (sp : spec) -> (sp, split st.ctx ~mp:sp.tmp 0 sp.ty)) sp with
      | Some (sp, (_, TName ([], "ref", [ c ]), cmp)) ->
          let env, _ =
            go st env x (Some { sp with ty = c; tmp = cmp; extra = []; top = true; origin = sp.origin; pty = None })
          in
          let env, v = result st env e ?hint ~source:Inferred ~ast:(sp.ty, sp.tmp) () in
          check_value st env e sp ~structural:false v;
          (env, v)
      | _ ->
          let env, _ = go st env x None in
          finish (result st env e ?hint ~source:Inferred ()))
  | Assert (p, _) -> (
      match logic_of st env p with
      | Some q ->
          oblige st env ~span:e.loc ~path:e.path ~origin:"assert" ~code:"refine/violated" q;
          finish (add_hyp env q, Opaque)
      | None -> finish (env, Opaque))
  | Assume p -> ( match logic_of st env p with Some q -> finish (add_hyp env q, Opaque) | None -> finish (env, Opaque))
  | Coerce _ | RuntimeCheck _ | If _ | Do _ | Let _ | LetQ _ | Letrec _ | Match _ | Unreachable | Todo _ | Parallel _ | Unsafe _ | Omit ->
      go st env ?hint e sp

(* A condition as a formula; a value that is not one (it cannot be, for a bool, but stay safe) is a
   fresh bool binder, so that no branch ever assumes [false] from it. *)
and as_prop st env (e : Tast.expr) v =
  match v with
  | P p -> (env, p)
  | _ ->
      let w = fresh_tmp st in
      if e.loc <> Loc.dummy then Hashtbl.replace st.srcs w e.loc;
      (bind st env ~name:w ~shown:w ~ty:e.ty ~sort:Bool ~source:Inferred ~user:false (), Holds (Var w))

(* A record update keeps the original's written type unless an updated field's declared type
   mentions a type parameter ([{p with item -1}] of a [(box nat)] is no [(box nat)]). *)
and update_keeps_type st ty fs =
  match decl_of st.ctx ty with
  | Some ({ decl = { tdef = Record fds; tparams; _ }; _ }, _) ->
      not (List.exists (fun (fd : Ast.field) -> List.mem fd.fname.name fs && mentions tparams fd.fty) fds)
  | _ -> true

and sub_spec sp c =
  match (sp, c) with Some sp, Some (t, mp) -> Some { sp with ty = t; tmp = mp; extra = []; top = true; pty = None } | _ -> None

(* An assert/assume predicate as a logic formula (exact ℤ: it is a predicate, not program code). *)
and logic_of st env (p : Tast.expr) =
  let local x = List.assoc_opt x env.names in
  match quote st.ctx ~mp:env.mp ~local p with
  | Some sexp -> (
      let binders = List.map (fun b -> (b.name, b.sort)) env.binders in
      let sexp = { sexp with Sexp.span = p.loc; path = p.path } in
      match parse st ~quiet:true ~mp:env.mp ~binders sexp with
      | Some q -> Some q
      | None -> (
          (* in a GADT arm a program condition may use [y : a] at the type an equation names
             ([(> y 0)] where [a = int]): such a binder stands for a fresh int (else bool), known
             to be nothing, never related to [y] *)
          let rec atoms (x : Sexp.t) = match x.node with Atom (Ident, n) -> [ n ] | Atom _ -> [] | List (_, xs) -> List.concat_map atoms xs in
          let used = atoms sexp in
          let abs = List.filter (fun b -> has_abs b.sort && List.mem b.name used) env.binders in
          let retry s' =
            let ren = List.map (fun b -> (b.name, fresh_tmp st)) abs in
            let rec rename (x : Sexp.t) =
              match x.node with
              | Atom (Ident, n) when List.mem_assoc n ren -> { x with node = Atom (Ident, List.assoc n ren) }
              | List (k, xs) -> { x with node = List (k, List.map rename xs) }
              | _ -> x
            in
            let bs = List.map (fun (_, w) -> (w, s')) ren @ binders in
            match parse st ~quiet:true ~mp:env.mp ~binders:bs (rename sexp) with
            | Some q ->
                List.iter (fun ((b : binder), w) -> st.decls <- (w, s') :: st.decls; Hashtbl.replace st.names w b.shown) (List.combine abs (List.map snd ren));
                Some q
            | None -> None
          in
          match if abs = [] then None else match retry Int with Some q -> Some q | None -> retry Bool with
          | Some q -> Some q
          | None -> parse st ~mp:env.mp ~binders sexp))
  | None ->
      report st.ctx
        (Diag.make ~code:"refine/bad-pred" ~span:p.loc ~path:p.path
           "this predicate is not in the predicate grammar (06 §2.3): it is neither checked nor assumed");
      None

and field_spec st ty f =
  match field_decl st.ctx ty f with
  | Some (a, mp) ->
      Some
        { ty = a; tmp = mp; extra = []; scope = []; sub = []; top = true; pty = field_ty st.ctx ty f; vars = []; code = "refine/violated";
          origin = Printf.sprintf "field `%s` of %s" f (Ty.to_string ty) }
  | _ -> None

and fields st env ty fs =
  List.fold_left
    (fun (env, acc) (f, (x : Tast.expr)) ->
      let env, v = go st env x (field_spec st ty f) in
      let env, t = value_term st env x v in
      (env, acc @ [ (f, t) ]))
    (env, []) fs

and ctor st env ?hint (e : Tast.expr) c args sp =
  let n = List.length args in
  let comps = match sp with Some sp -> components st.ctx ~mp:sp.tmp sp.ty c n | None -> List.init n (fun _ -> None) in
  let decl = match ctor_decl_args st.ctx e.ty c with Some d when List.length d = n -> List.map Option.some d | _ -> List.init n (fun _ -> None) in
  let arg_tys = Option.value (ctor_arg_tys st.ctx e.ty c) ~default:[] in
  let rec walk env i acc = function
    | [] -> (env, List.rev acc)
    | ((a : Tast.expr), comp, d) :: rest ->
        (* the declared argument type, at its program type at this instance *)
        let dspec (t, mp) =
          { ty = t; tmp = mp; extra = []; scope = []; sub = []; top = true; pty = List.nth_opt arg_tys (i - 1); vars = []; code = "refine/violated";
            origin = Printf.sprintf "argument %d of constructor %s" i c }
        in
        let env, v =
          match d with
          | Some dt when comp = None || comp = d ->
              (* the expected component is the declared argument type: one check, the declaration's *)
              go st env a (Some (dspec dt))
          | _ ->
              let env, v = go st env a (sub_spec sp comp) in
              Option.iter (fun dt -> check_value st env a (dspec dt) v) d;
              (env, v)
        in
        let env, t = value_term st env a v in
        walk env (i + 1) (t :: acc) rest
  in
  let env, terms = walk env 1 [] (List.combine args (List.combine comps decl) |> List.map (fun (a, (c, d)) -> (a, c, d))) in
  let env, v =
    result st env e ?hint ~facts:(fun v -> reveal st.ctx env.mp (Lift.ctor_eqs st.ctx.lift ~ctor:c ~result_sort:(sort_of e.ty) ~v ~args:terms)) ~source:Inferred ()
  in
  let env = match term_of v with Some t -> add_cfact env { cf_v = t; cf_ctor = base c; cf_sort = sort_of e.ty; cf_args = terms } | None -> env in
  (match sp with
  | Some sp ->
      (* an Error builds no value of the Ok type, so owes none of its refinements or invariants (06 §7.5);
         a nullary constructor holds no value of its type's parameters: nothing inside to check *)
      let skip = match (c, Ty.repr e.ty) with "Error", TCon ({ name = "result"; _ }, _) -> [ 0 ] | _ -> [] in
      check_value st env e sp ~structural:(n > 0 && List.for_all Option.is_none comps) ~skip v
  | None -> ());
  (env, v)

and list_lit st env ?hint (e : Tast.expr) es sp =
  let n = List.length es in
  let comps = match sp with Some sp -> components st.ctx ~mp:sp.tmp sp.ty "::" 2 | None -> [ None; None ] in
  let elt = List.hd comps in
  let env, terms = List.fold_left (fun (env, acc) x -> let env, v = go st env x (sub_spec sp elt) in let env, t = value_term st env x v in (env, acc @ [ t ])) (env, []) es in
  let s = sort_of e.ty in
  let cell env ~last ~ctor ~args facts =
    let env, v =
      if last then result st env e ?hint ~facts ~source:Inferred ()
      else
        let name = fresh_tmp st in
        let env = bind st env ~name ~shown:name ~ty:e.ty ~sort:s ~facts:(facts (Var name)) ~source:Inferred ~user:false () in
        (env, of_var name s)
    in
    match term_of v with Some t -> (add_cfact env { cf_v = t; cf_ctor = ctor; cf_sort = s; cf_args = args }, v) | None -> (env, v)
  in
  let lift = st.ctx.lift in
  let env, nil = cell env ~last:(n = 0) ~ctor:"[]" ~args:[] (fun v -> Lift.ctor_eqs lift ~ctor:"[]" ~result_sort:s ~v ~args:[]) in
  let env, v, _ =
    List.fold_right
      (fun h (env, tl, k) ->
        let tl = Option.get (term_of tl) in
        let env, v = cell env ~last:(k = 1) ~ctor:"::" ~args:[ h; tl ] (fun v -> Lift.ctor_eqs lift ~ctor:"::" ~result_sort:s ~v ~args:[ h; tl ]) in
        (env, v, k - 1))
      terms (env, nil, n)
  in
  (match sp with Some sp -> check_value st env e sp ~structural:(elt = None) v | None -> ());
  (env, v)

and var st env ?hint (e : Tast.expr) =
  match e.e with
  | Var { ml; path = []; _ } when List.mem_assoc ml env.names -> (
      match List.assoc ml env.names with
      | L n ->
          (match List.assoc_opt n env.lams with Some l -> escape st l | None -> ());
          (* the binder's own sort: in a GADT arm an occurrence may be typed at another (go forgets it) *)
          let s = match List.find_opt (fun b -> b.name = n) env.binders with Some b -> probe_hit e.path b; b.sort | None -> sort_of e.ty in
          (env, of_var n s)
      | Opaque_local id ->
          let n, s =
            match Hashtbl.find_opt st.lazies id with
            | Some b -> b
            | None ->
                let b = (fresh_logic st ml, sort_of e.ty) in
                Hashtbl.replace st.names (fst b) ml;
                st.decls <- b :: st.decls;
                Hashtbl.replace st.lazies id b;
                b
          in
          (List.fold_left add_hyp env (implicit st env (Var n) s), of_var n s))
  | Var { ml; path; def; _ } -> (
      let w = written ml path in
      match (binding def path ml, Option.bind def (fun q -> List.assoc_opt (Lift.resolved q) (scope st.ctx env.mp).consts)) with
      | Measure.Top _, Some n -> (env, T (Num n, Int))
      | Prelude, _ when path = [] && (ml = "/" || ml = "mod") ->
          (* [/] and [mod] as values are [(lambda (a d) (/ a d))]: the divisor has no
             hypothesis here *)
          call st env ?hint e ~fty:e.ty (operator_sig ml) []
      | Top q, _ when val_view st env q <> None ->
          let rty, vmp = Option.get (val_view st env q) in
          let s = sort_of e.ty in
          result st env e ?hint
            ~facts:(fun v -> List.filter_map (inst st ~quiet:true ~scope:[] ~sub:[] v s) (preds_of st.ctx ~mp:vmp rty))
            ~source:(Callee w) ~ast:(rty, vmp) ()
      | _ -> (
          match fn_sig st env e with
          | Some sg -> call st env ?hint e ~fty:e.ty sg []
          | None -> result st env e ?hint ~source:(Callee w) ()))
  | _ -> result st env e ?hint ~source:Inferred ()

(* [/] and [mod] as functions (06 §13: [(val / : (-> (a : int) (d : {d : int | (<> d 0)}) int))]). *)
and operator_sig op =
  let int = Ast.TName ([], "int", []) in
  let d = Ast.TRefine ("d", int, slist [ ident "<>"; ident "d"; atom Int "0" ]) in
  { sname = op ^ " used as a value"; smp = []; sparams = [ (Some "a", int); (Some "d", d) ]; sret = int; srequires = []; sensures = [];
    sdecreases = None; squal = []; sdefaults = [] }

(* The signature of a function expression: a top-level fn, a refined prelude item, or a local whose
   written type is an arrow (a parameter of arrow type). *)
and fn_sig st env (f : Tast.expr) =
  match f.e with
  | Var { ml; path = []; _ } when List.mem_assoc ml env.names -> (
      match List.assoc ml env.names with
      | L n -> (
          match List.assoc_opt n env.asts with
          | Some (a, amp) -> (
              match split st.ctx ~mp:amp 0 a with
              | _, TArrow (ps, r), smp -> Some { sname = ml; smp; sparams = ps; sdefaults = []; sret = r; srequires = []; sensures = []; sdecreases = None; squal = [] }
              | _ -> None)
          | None -> None)
      | Opaque_local _ -> None)
  | Var { ml; path; def; _ } -> (
      let w = written ml path in
      match binding def path ml with
      | Top q when List.mem q st.ctx.measures -> None
      | Top q -> Option.map (fun sg -> { sg with sname = w }) (fn_view st env q)
      | _ -> List.assoc_opt w st.ctx.nli)
  | _ -> None

and division st env ?hint ?op (e : Tast.expr) a b =
  let op = match op with Some o -> o | None -> ( match e.e with Rem _ -> "mod" | _ -> "/") in
  let env, ta = eval_term st env a in
  let env, ta = int_operand st env a ta in
  let env, tb = eval_term st env b in
  let env, tb = int_operand st env b tb in
  let literal = match tb with Num k when k <> 0 -> Some k | _ -> None in
  let env =
    match literal with
    | Some _ -> env
    | None ->
        oblige st env ~span:b.loc ~path:b.path ~site:(e.loc, e.path) ~origin:("precondition of argument 2 of " ^ op) ~code:"refine/precondition"
          ~expected:"{d : int | (<> d 0)}" ?actual:(actual env tb) (Not (Eq (tb, Num 0)));
        add_hyp env (Not (Eq (tb, Num 0)))
  in
  let facts v =
    match literal with
    | Some k -> [ guarded_arith v (if op = "/" then Div (ta, k) else Mod (ta, k)) ]
    | None -> [ Eq (v, if op = "/" then DivU (ta, tb) else RemU (ta, tb)) ]
  in
  result st env e ?hint ~facts ~source:Inferred ()

and generic st env ?hint ?(callee = "") (e : Tast.expr) (f : Tast.expr option) args =
  let env = match f with Some f -> fst (go st env f None) | None -> env in
  let env = List.fold_left (fun env a -> fst (go st env a None)) env args in
  result st env e ?hint ~source:(if callee = "" then Inferred else Callee callee) ()

and app st env ?hint ?expect (e : Tast.expr) (f : Tast.expr) args =
  match f.e with
  | Var { ml; path; def; _ } when not (path = [] && List.mem_assoc ml env.names) -> (
      let w = written ml path in
      match binding def path ml with
      | Top q when List.mem q st.ctx.measures ->
          let env, ts = List.fold_left (fun (env, acc) a -> let env, t = eval_term st env a in (env, acc @ [ t ])) (env, []) args in
          let s = sort_of e.ty in
          let m = Measure (String.concat "." q, s, ts) in
          let fact v = match s with Int -> guarded_arith v m | Bool -> Iff (holds v, Holds m) | _ -> Eq (v, m) in
          result st env e ?hint ~facts:(fun v -> [ fact v ]) ~source:Inferred ()
      | Top _ -> (
          match fn_sig st env f with
          | Some sg -> call st env ?hint ?expect e ~fty:f.ty sg args
          | None -> generic st env ?hint ~callee:w e None args)
      | Prelude when path = [] && (ml = "/" || ml = "mod") && List.length args = 2 ->
          (* the eta-expanded operator applied in full (a synthetic call of [/] used as a value) *)
          division st env ?hint ~op:ml e (List.nth args 0) (List.nth args 1)
      | Prelude when path = [] && (ml = "/" || ml = "mod") -> call st env ?hint e ~fty:f.ty (operator_sig ml) args
      | Prelude when path = [] && List.mem ml Measure.prelude_ops -> op st env ?hint e ml args
      | Prelude when List.mem ml [ "Int.abs"; "Int.max"; "Int.min" ] -> (
          let env, ts = List.fold_left (fun (env, acc) a -> let env, t = eval_term st env a in (env, acc @ [ t ])) (env, []) args in
          let fact v =
            match (ml, ts) with
            | "Int.abs", [ x ] -> [ guarded_arith v (Ite (Lt (x, Num 0), Neg x, x)) ]
            | "Int.max", [ x; y ] -> [ Eq (v, Ite (Ge (x, y), x, y)) ]
            | "Int.min", [ x; y ] -> [ Eq (v, Ite (Le (x, y), x, y)) ]
            | _ -> []
          in
          result st env e ?hint ~facts:fact ~source:(Callee w) ())
      | _ -> (
          match fn_sig st env f with
          | Some sg -> call st env ?hint ?expect e ~fty:f.ty sg args
          | None -> generic st env ?hint ~callee:w e None args))
  | Var { ml; path = []; _ } when (match List.assoc_opt ml env.names with Some (L n) -> (match List.assoc_opt n env.lams with Some l -> List.length l.lparams = List.length args | None -> false) | _ -> false) ->
      (* a direct call of a let-bound lambda: the arguments flow into its parameters' κs *)
      let l = match List.assoc ml env.names with L n -> List.assoc n env.lams | Opaque_local _ -> assert false in
      let env, ts = List.fold_left (fun (env, acc) a -> let env, t = eval_term st env a in (env, acc @ [ t ])) (env, []) args in
      List.iter2 (fun k t -> kclause st k ~hyps:(List.rev env.hyps) ~cfacts:(List.rev env.cfacts) (Some [ t ])) l.lparams ts;
      result st env e ?hint ~facts:(fun v -> [ kapp l.lres (v :: ts) ]) ~source:Inferred ()
  | Var _ -> (
      match fn_sig st env f with
      | Some sg -> call st env ?hint ?expect e ~fty:f.ty sg args
      | None -> generic st env ?hint e (Some f) args)
  | _ -> generic st env ?hint e (Some f) args

(* Program operators: comparisons and connectives are formulas, [and]/[or] short-circuit, integer
   [+ - neg *] get guarded results (06 §2.2). *)
and op st env ?hint (e : Tast.expr) ml args =
  let terms env = List.fold_left (fun (env, acc) a -> let env, v = go st env a None in (env, acc @ [ v ])) (env, []) args in
  let int_args = List.for_all is_int args in
  let arith ex env = result st env e ?hint ~facts:(fun v -> [ guarded_arith v ex ]) ~source:Inferred () in
  match (ml, args) with
  | ("and" | "or"), first :: rest ->
      let env, v0 = go st env first None in
      let env, ps =
        List.fold_left
          (fun (env, ps) b ->
            (* in (and a b), a holds while b is evaluated; in (or a b), (not a) does *)
            let c = if ml = "and" then conj ps else conj (List.map (fun p -> Not p) ps) in
            let env_b = add_hyp env c in
            let after, vb = go st env_b b None in
            let after, pb = as_prop st after b vb in
            let env = match delta env_b after with [] -> env | d -> add_hyp env (Imp (c, conj d)) in
            (env, ps @ [ pb ]))
          (let env, p0 = as_prop st env first v0 in (env, [ p0 ])) rest
      in
      (env, P (if ml = "and" then And ps else Or ps))
  | "not", [ a ] -> let env, v = go st env a None in let env, p = as_prop st env a v in (env, P (Not p))
  | ("=" | "<>"), [ (a : Tast.expr); _ ] -> (
      let env, vs = terms env in
      let p =
        match vs with
        | [ P x; P y ] -> Some (Iff (x, y))
        | [ T (x, s); T (y, s') ] when s = s' && not (may_float st.ctx.defs a.ty) -> Some (Eq (x, y))
        | _ -> None
      in
      match p with
      | Some p -> (env, P (if ml = "=" then p else Not p))
      | None -> result st env e ?hint ~source:Inferred ())
  | ("<" | "<=" | ">" | ">="), [ _; _ ] when int_args -> (
      let env, vs = terms env in
      match List.filter_map term_of vs with
      | [ x; y ] -> (env, P (match ml with "<" -> Lt (x, y) | "<=" -> Le (x, y) | ">" -> Gt (x, y) | _ -> Ge (x, y)))
      | _ -> result st env e ?hint ~source:Inferred ())
  | ("=>" | "<=>"), [ _; _ ] -> (
      let env, vs = terms env in
      match vs with
      | [ x; y ] -> (env, P (if ml = "=>" then Imp (prop_of x, prop_of y) else Iff (prop_of x, prop_of y)))
      | _ -> (env, Opaque))
  | ("+" | "-" | "*"), [ _; _ ] when int_args && is_int e -> (
      let env, vs = terms env in
      match List.filter_map term_of vs with
      | [ x; y ] -> (
          match (ml, x, y) with
          | "+", _, _ -> arith (Add (x, y)) env
          | "-", _, _ -> arith (Sub (x, y)) env
          | _, Num k, _ -> arith (Scale (k, y)) env
          | _, _, Num k -> arith (Scale (k, x)) env
          | _ ->
              (* the value is the wrapped product [mulw]; it is the ℤ product [mul] only
                 when that is in range (the bridge, emitted here so it travels with the obligation).
                 [v]'s own (in_range v) comes with the binder: an unguarded (= v (mul x y)) would let
                 the instances about [mul] prove false. *)
              result st env e ?hint
                ~facts:(fun v -> [ Eq (v, MulW (x, y)); Imp (In_range (MulU (x, y)), Eq (MulW (x, y), MulU (x, y))) ])
                ~source:Inferred ())
      | _ -> result st env e ?hint ~source:Inferred ())
  | "neg", [ _ ] when int_args && is_int e -> (
      let env, vs = terms env in
      match List.filter_map term_of vs with [ x ] -> arith (Neg x) env | _ -> result st env e ?hint ~source:Inferred ())
  | _ -> generic st env ?hint ~callee:ml e None args

(* The parameter types of an arrow, the first [n] (fewer when the arrow is shorter), and what is left. *)
and arrow_params (t : Ty.t) n =
  if n = 0 then ([], t)
  else match Ty.repr t with TArrow (_, a, r) -> let ps, rest = arrow_params r (n - 1) in (a :: ps, rest) | _ -> ([], t)

and arrow_refined st ~mp pty =
  match split st.ctx ~mp 0 pty with
  | _, TArrow (ps, r), smp ->
      List.exists (fun (_, t) -> preds_of st.ctx ~mp:smp t <> [] || deep st.ctx ~mp:smp t) ps
      || preds_of st.ctx ~mp:smp r <> [] || deep st.ctx ~mp:smp r
  | _ -> false

(* A function passed where a refined arrow is expected (06 §7.4, contravariant arguments, covariant
   result): for fresh arguments satisfying the expected argument refinements, the function's own
   preconditions hold and its result has the expected refinement. A lambda's body is checked with
   its parameters so refined; a named function through its signature; anything else is unknown. *)
and arrow_value st env ?(code = "refine/precondition") ?(outer = ([], [])) (a : Tast.expr) pty mp ~origin =
  (* [outer]: the enclosing call's earlier named arguments (their sorts, their terms), which the
     arrow's refinements may mention ([Par.for]'s [lo] and [hi], 07 §6) *)
  let oscope, osub = outer in
  match split st.ctx ~mp 0 pty with
  | _, TArrow (eps, _), _ when List.exists (fun (pn, _) -> match Ast.lbl_of_name pn with Optional _ -> true | _ -> false) eps ->
      (* an optional component's argument is an option the function may not
         receive at all; v0 does not check a function against such a refined arrow *)
      oblige st env ~span:a.loc ~path:a.path ~origin:"a function into a refined arrow with an optional component is not checked" ~code:"refine/unsupported"
        ~expected:(ast_text pty) False
  | _, TArrow (eps, eret), emp ->
      let n = List.length eps in
      let tys, rty = arrow_params a.ty n in
      if List.length tys = n then (
        let env, named, ws =
          List.fold_left2
            (fun (env, named, ws) (pn, et) ty ->
              let w = fresh_tmp st in
              (* shown as the lambda's own parameter, else the parameter's name, else its refinement binder *)
              let k = List.length ws in
              let shown =
                match (a.e, pn, preds_of st.ctx ~mp:emp et) with
                | Lambda (ps, _), _, _ when List.length ps = n -> fst (List.nth ps k)
                | _, Some x, _ -> Option.value (Ast.arg_name (Some x)) ~default:x
                | _, None, (b, _, _) :: _ -> b
                | _ -> Printf.sprintf "argument %d" (k + 1)
              in
              Hashtbl.replace st.shown_as w (Var shown);
              let s = sort_of ty in
              let scope = List.map (fun (x, s, _) -> (x, s)) named @ oscope and sub = List.map (fun (x, _, w) -> (x, Var w)) named @ osub in
              let facts = List.filter_map (inst st ~scope ~sub (Var w) s) (preds_of st.ctx ~mp:emp et) in
              let env = bind st env ~name:w ~shown:w ~ty ~sort:s ~facts ~source:Inferred ~user:false () in
              (env, (match Ast.arg_name pn with Some x -> named @ [ (x, s, w) ] | None -> named), ws @ [ (w, ty) ]))
            (env, [], []) eps tys
        in
        let rsp =
          { ty = eret; tmp = emp; extra = []; scope = List.map (fun (x, s, _) -> (x, s)) named @ oscope;
            sub = List.map (fun (x, _, w) -> (x, Var w)) named @ osub; origin; code; top = true; pty = None; vars = [] }
        in
        match a.e with
        | Lambda (ps, body) when List.length ps = n ->
            let env = List.fold_left2 (fun env (x, _) (w, _) -> { env with names = (x, L w) :: env.names }) env ps ws in
            ignore (go st env body (Some rsp))
        | _ ->
            let env = List.fold_left (fun env (w, _) -> { env with names = (w, L w) :: env.names }) env ws in
            let args = List.map (fun (w, ty) -> { a with Tast.e = Var { ml = w; path = []; pure = true; def = None; nli = None; lemma = false }; ty }) ws in
            ignore (go st env { a with e = App (a, args); ty = rty } (Some rsp)))
  | _ -> ()

(* A function value [e] (its term [t]) flowing into the refined arrow type [expected]: a lambda is
   checked where it is built ({!leaf}); a variable (a named fn, a refined prelude item, a local of
   written arrow type) by refined subtyping of its signature ({!arrow_value}); a value whose written
   arrow type is known by subtyping of that type; anything else fails, since nothing is known of
   what it returns. *)
and arrow_flow st env (e : Tast.expr) t ~expected:(ety, emp) ~origin ~code =
  let rec bare (x : Tast.expr) = match x.e with Coerce (y, _) | RuntimeCheck (_, _, y) -> bare y | _ -> x in
  let x = bare e in
  match x.e with
  | Var _ -> arrow_value st env ~code x ety emp ~origin
  | _ -> (
      match Option.bind t (ast_of env) with
      | Some (a, amp) when is_arrow st.ctx ~mp:amp a -> arrow_typed st env ~ty:e.ty ~actual:(a, amp) ~expected:(ety, emp) ~at:e ~origin ~code
      | _ -> opaque_fn st env e ~expected:(ety, emp))

and is_arrow ctx ~mp t = match split ctx ~mp 0 t with _, TArrow _, _ -> true | _ -> false

(* A function value of program type [ty] known by its written arrow type [actual], against
   [expected]: a binder of that type, called on fresh arguments ({!arrow_value}). *)
and arrow_typed st env ~ty ~actual ~expected:(ety, emp) ~(at : Tast.expr) ~origin ~code =
  let w = fresh_tmp st in
  Hashtbl.replace st.names w "the function value";
  let env = bind st env ~name:w ~shown:w ~ty ~sort:(sort_of ty) ~source:Inferred ~ast:actual ~user:false () in
  let ml = "the function value" in
  let env = { env with names = (ml, L w) :: env.names } in
  arrow_value st env ~code { at with e = Var { ml; path = []; pure = true; def = None; nli = None; lemma = false }; ty } ety emp ~origin

(* A function value nothing is known of, flowing into a refined arrow type (a type-variable position
   instantiated to one is not checked: refine/unsupported, not a violation). *)
and opaque_fn st env (e : Tast.expr) ~expected:(ety, _) =
  oblige st env ~span:e.loc ~path:e.path ~origin:"function value" ~code:"refine/unsupported" ~expected:(ast_text ety) False

(* ---------- type variables at a call ---------- *)

(* The type variables of a written type read in module [mp] (a name no type declares). *)
and tyvars st ~mp (t : Ast.ty) =
  let acc = ref [] in
  let rec go (t : Ast.ty) =
    match t with
    | TVar v -> if find_type st.ctx mp [] v = None && not (List.mem v !acc) then acc := v :: !acc
    | TName (_, _, a) -> List.iter go a
    | TTuple ts -> List.iter go ts
    | TArrow (a, r) -> List.iter (fun (_, t) -> go t) a; go r
    | TRefine (_, b, _) | TSendable b -> go b
    | TResult (t, RowType e) -> go t; go e
    | TResult (t, Row r) -> go t; List.iter (fun (_, ts) -> List.iter go ts) r
  in
  go t;
  List.rev !acc

(* The written type of an argument known before it is walked: a variable's. *)
and peek_ast st env (a : Tast.expr) =
  match a.e with
  | Coerce (x, _) | RuntimeCheck (_, _, x) -> peek_ast st env x
  | Var { ml; path = []; _ } when List.mem_assoc ml env.names -> (
      match List.assoc ml env.names with L n -> List.assoc_opt n env.asts | Opaque_local _ -> None)
  | Var { ml; path; def; _ } -> (
      match binding def path ml with
      | Top q when not (List.mem q st.ctx.measures) -> (
          match val_view st env q with
          | Some v -> Some v
          | None -> Option.map (fun (sg : sigt) -> (Ast.TArrow (sg.sparams, sg.sret), sg.smp)) (fn_view st env q))
      | _ -> None)
  | _ -> None

(* A predicate that names nothing but its own binder, logic constants and resolved items: it means
   the same in the callee's scope. *)
and closed_pred st b (s : Sexp.t) =
  let rec ok (s : Sexp.t) =
    match s.node with
    | Atom (Ident, x) -> x = b || x = "true" || x = "false" || pname_of st.ctx s x <> None
    | Atom _ -> true
    | List (_, { node = Atom (Ident, "."); _ } :: r :: _) -> ok r
    | List (_, h :: args) -> (match h.node with Atom _ -> true | List _ -> ok h) && List.for_all ok args
    | List (_, []) -> true
  in
  ok s

and closed_ty st ~mp depth (t : Ast.ty) =
  depth < 16
  &&
  let ps, s, smp = split st.ctx ~mp 0 t in
  List.for_all (fun (b, p, _) -> closed_pred st b p) ps
  &&
  match s with
  | TArrow (a, r) -> List.for_all (fun (_, x) -> not (has_refinement st.ctx ~mp:smp x)) a && not (has_refinement st.ctx ~mp:smp r)
  | _ -> List.for_all (closed_ty st ~mp:smp (depth + 1)) (positions s)

(* A written type read in [mp] with its declared type names qualified from the root, so that it
   reads the same in any module. *)
and absolute st ~mp (t : Ast.ty) : Ast.ty =
  let q p n = Option.map (fun (d : tdecl) -> d.tmp) (find_type st.ctx mp p n) in
  let rec go (t : Ast.ty) : Ast.ty =
    match t with
    | TVar n -> ( match q [] n with Some tmp -> TName (tmp, n, []) | None -> t)
    | TName (p, n, a) -> TName ((match q p n with Some tmp -> tmp | None -> p), n, List.map go a)
    | TTuple ts -> TTuple (List.map go ts)
    | TArrow (a, r) -> TArrow (List.map (fun (x, t) -> (x, go t)) a, go r)
    | TRefine (v, b, p) -> TRefine (v, go b, p)
    | TResult (t, RowType e) -> TResult (go t, RowType (go e))
    | TResult (t, Row r) -> TResult (go t, Row (List.map (fun (c, ts) -> (c, List.map go ts)) r))
    | TSendable t -> TSendable (go t)
  in
  go t

and type_head st ~mp p n = match find_type st.ctx mp p n with Some { tmp; _ } -> tmp @ [ n ] | None -> p @ [ n ]

(* The type variables of the callee's written type [p] (module [mp]) matched against the written
   type [a] (module [amp]) of a value: each variable with the type it stands at there, and whether
   that position is invariant (a cell's contents, a mutable field, an arrow). A type whose
   predicates name the caller's binders binds nothing. *)
and match_tyvars st ~mp ~inv (p : Ast.ty) (a, amp) : (string * Ast.ty * bool) list =
  match p with
  | TVar v when find_type st.ctx mp [] v = None -> if closed_ty st ~mp:amp 0 a then [ (v, absolute st ~mp:amp a, inv) ] else []
  | _ -> (
      let _, ps, pmp = split st.ctx ~mp 0 p in
      let _, s, smp = split st.ctx ~mp:amp 0 a in
      let each inv xs ys = List.concat (List.map2 (fun x y -> match_tyvars st ~mp:pmp ~inv x (y, smp)) xs ys) in
      match (ps, s) with
      | TVar _, _ when ps <> p -> match_tyvars st ~mp:pmp ~inv ps (a, amp)
      | TName (pp, pn, pargs), TName (ap, an, aargs)
        when List.length pargs = List.length aargs && type_head st ~mp:pmp pp pn = type_head st ~mp:smp ap an ->
          let vs = variances st ps pmp (List.length pargs) in
          List.concat (List.map2 (fun v (x, y) -> match_tyvars st ~mp:pmp ~inv:(inv || v = Variance.Inv) x (y, smp)) vs (List.combine pargs aargs))
      | TTuple xs, TTuple ys when List.length xs = List.length ys -> each inv xs ys
      | TResult (x, RowType ex), TResult (y, RowType ey) -> each inv [ x; ex ] [ y; ey ]
      | TResult (x, _), TResult (y, _) -> each inv [ x ] [ y ]
      | TArrow (xs, xr), TArrow (ys, yr) when List.length xs = List.length ys -> each true (List.map snd xs @ [ xr ]) (List.map snd ys @ [ yr ])
      | _ -> [])

(* A call through a signature (06 §4.4): each argument's refinement and the requires contract with
   the named arguments substituted, decreases at a recursive call, then the result with the
   callee's postcondition. A partial application (or a function used as a value) has unknown
   values for the missing arguments, whose refinements must then hold for any value; the result of
   an over-application is unknown. *)
and call st env ?hint ?expect (e : Tast.expr) ~fty (sg : sigt) args =
  (* a fn its module's signature shows assumes the module's invariants of its parameters: a call
     from inside the module establishes them, as refinements of their types (06 §7.5) *)
  let sg =
    match List.rev sg.squal with
    | _ :: rm when Hashtbl.mem st.ctx.visible sg.squal && is_prefix (List.rev rm) env.mp -> (
        let m = List.rev rm in
        match List.filter (fun i -> i.imod = m) st.ctx.invs with
        | [] -> sg
        | invs -> { sg with sparams = List.map (fun (pn, t) -> (pn, with_invs st.ctx ~mp:sg.smp invs t)) sg.sparams })
    | _ -> sg
  in
  let n = List.length sg.sparams in
  let given = List.filteri (fun i _ -> i < n) args and extra = List.filteri (fun i _ -> i >= n) args in
  let ptys, rty = arrow_params fty n in
  if List.length ptys <> n then generic st env ?hint ~callee:sg.sname e None args
  else
    (* each canonical argument stands for its parameter's body value
       ({!Tast.param_value}). An optional without a default is the option itself ([Omit] is
       [None]); a defaulted one is the payload of [~x:e], the default when omitted (a literal, or
       an earlier parameter's value; any other atom is unknown), and unknown for an opaque [?x:e],
       whose payload is checked against the parameter type. An unknown value satisfies the
       parameter's refinement: every caller path establishes it (the definition checks [d]). *)
    let ptys = List.map2 (fun (pn, _) t -> vc_param_ty sg.sdefaults pn t) sg.sparams ptys in
    let sg = { sg with sparams = List.map (fun (pn, w) -> (pn, vc_param sg.sdefaults (pn, w))) sg.sparams } in
    let earlier i (d : Tast.expr) =
      match d.e with
      | Var { ml; path = []; def = None; _ } ->
          List.find_map (fun (j, (pn, _)) -> if j < i && Ast.arg_name pn = Some ml then Some j else None) (List.mapi (fun j p -> (j, p)) sg.sparams)
      | _ -> None
    in
    let at (a : Tast.expr) (d : Tast.expr) = { d with Tast.loc = a.loc; path = a.path } in
    let kinds =
      List.mapi
        (fun i (a : Tast.expr) ->
          match Option.map (fun (pn, _) -> Ast.lbl_of_name pn) (List.nth_opt sg.sparams i) with
          | Some (Optional x) -> (
              match (List.assoc_opt x sg.sdefaults, a.e) with
              | None, Omit -> `Expr { a with e = Ctor { ml = "None"; path = []; args = []; row_tag = false; fields = None } }
              | None, _ -> `Expr a
              | Some d, _ -> (
                  match (Tast.param_value (POptional (x, Some d)) a, a.e, d.e) with
                  | _, Omit, Lit _ -> `Expr (at a d)
                  | _, Omit, _ -> ( match earlier i d with Some j -> `Term j | None -> `Fresh None)
                  | Some v, _, _ -> `Expr v
                  | None, _, _ -> `Fresh (Some a)))
          | _ -> `Expr a)
        given
    in
    let given = List.map2 (fun k (a : Tast.expr) -> match k with `Expr x -> x | `Term _ | `Fresh _ -> a) kinds given in
    let origin i =
      (* 06 §5: a lemma's preconditions read as the lemma's, a sig or .nli lemma's folded into its parameters too *)
      if Tast.is_lemma_call e then Printf.sprintf "precondition of lemma `%s`" sg.sname else Printf.sprintf "precondition of argument %d of %s" (i + 1) sg.sname
    in
    let named_of acc =
      List.filter_map (fun ((pn, _), ty, _, t) -> Option.map (fun n -> (n, sort_of ty, t)) (Ast.arg_name pn)) acc
    in
    (* the arguments, in order; a refinement inside an argument's type is checked against the
       earlier arguments; a function argument against a refined arrow by [arrow_value] *)
    (* the callee's type variables instantiated with what is known of the arguments and of the
       expected result: bindings from the variables passed at
       invariant positions first, then from the expected type, then from the variables passed at
       covariant positions; a variable an argument was checked against unbound stays unrefined *)
    let tsub = ref [] and frozen = ref [] in
    let add (v, t, _) = if not (List.mem_assoc v !tsub || List.mem v !frozen) then tsub := (v, t) :: !tsub in
    let peeked =
      List.concat
        (List.mapi
           (fun i (_, pty) ->
             match List.nth_opt kinds i with
             | Some (`Expr a) -> ( match peek_ast st env a with Some a -> match_tyvars st ~mp:sg.smp ~inv:false pty a | None -> [])
             | _ -> [])
           sg.sparams)
    in
    List.iter add (List.filter (fun (_, _, inv) -> inv) peeked);
    (match expect with Some x -> List.iter add (match_tyvars st ~mp:sg.smp ~inv:false sg.sret x) | None -> ());
    List.iter add peeked;
    let inst_ty t = subst_ast !tsub t in
    let freeze t = List.iter (fun v -> if not (List.mem_assoc v !tsub) then frozen := v :: !frozen) (tyvars st ~mp:sg.smp t) in
    let env, vals =
      List.fold_left
        (fun (env, acc) ((pn, pty), ty) ->
          let i = List.length acc in
          let pty = inst_ty pty in
          match (List.nth_opt given i, List.nth_opt kinds i) with
          | Some (a : Tast.expr), Some (`Term j) ->
              (* an omitted optional defaulting to the earlier parameter [j]: its value *)
              freeze pty;
              let _, _, _, tj = List.nth acc j in
              (env, acc @ [ ((pn, pty), ty, a, tj) ])
          | Some (a : Tast.expr), Some (`Fresh opt) ->
              freeze pty;
              let named = named_of acc in
              let scope = List.map (fun (n, s, _) -> (n, s)) named and sub = List.map (fun (n, _, t) -> (n, t)) named in
              (* [?x:o]: the option's payload, when there is one, satisfies the parameter type *)
              let env =
                match opt with
                | Some (o : Tast.expr) ->
                    let opty = Ast.TName ([], "option", [ pty ]) and oty = Ty.option_ ty in
                    fst
                      (go st env o
                         (Some
                            { ty = opty; tmp = sg.smp; extra = []; scope; sub; origin = origin i; code = "refine/precondition"; top = false;
                              pty = Some oty; vars = vars_at st ~mp:sg.smp opty oty }))
                | None -> env
              in
              let w = fresh_tmp st in
              Hashtbl.replace st.shown_as w (Var (match Ast.arg_name pn with Some x -> x | None -> Printf.sprintf "argument %d" (i + 1)));
              let facts = List.filter_map (inst st ~scope ~sub (Var w) (sort_of ty)) (preds_of st.ctx ~mp:sg.smp pty) in
              let env = bind st env ~name:w ~shown:w ~ty ~sort:(sort_of ty) ~facts ~source:Inferred ~user:false () in
              (env, acc @ [ ((pn, pty), ty, a, Var w) ])
          | None, _ ->
              freeze pty;
              let w = fresh_tmp st in
              (* a missing argument reads as the parameter it stands for *)
              Hashtbl.replace st.shown_as w (Var (match Ast.arg_name pn with Some x -> x | None -> Printf.sprintf "argument %d" (i + 1)));
              let env = bind st env ~name:w ~shown:w ~ty ~sort:(sort_of ty) ~source:Inferred ~user:false () in
              (* an option-bound optional's refinement is on its
                 payload, which [(option T)]'s top level does not carry: a missing argument's
                 payload is any value, so the payload refinement must hold for any value, as a
                 missing positional argument's does *)
              (match (Ast.lbl_of_name pn, pty, Ty.repr ty) with
              | Optional _, Ast.TName ([], "option", [ w0 ]), Ty.TCon ({ modpath = []; name = "option" }, [ pt ]) when not (List.mem_assoc (Option.value (Ast.arg_name pn) ~default:"") sg.sdefaults) ->
                  let named = named_of acc in
                  let scope = List.map (fun (n, s, _) -> (n, s)) named and sub = List.map (fun (n, _, t) -> (n, t)) named in
                  let p = fresh_tmp st in
                  Hashtbl.replace st.shown_as p (Var (Printf.sprintf "the Some value of %s" (Option.value (Ast.arg_name pn) ~default:"the argument")));
                  let penv = bind st env ~name:p ~shown:p ~ty:pt ~sort:(sort_of pt) ~source:Inferred ~user:false () in
                  let preds = preds_of st.ctx ~mp:sg.smp w0 in
                  let expected = expected_text pt preds in
                  List.iter
                    (fun pr ->
                      match inst st ~scope ~sub (Var p) (sort_of pt) pr with
                      | Some goal ->
                          let origin, code = origin_of st.ctx pr ~origin:(origin i) ~code:"refine/precondition" in
                          oblige st penv ~span:e.loc ~path:e.path ~origin ~code ?expected goal
                      | None -> ())
                    preds;
                  if deep st.ctx ~mp:sg.smp w0 || arrow_refined st ~mp:sg.smp w0 then
                    oblige st penv ~span:e.loc ~path:e.path ~origin:(origin i) ~code:"refine/precondition" ?expected False
              | _ -> ());
              (env, acc @ [ ((pn, pty), ty, e, Var w) ])
          | Some (a : Tast.expr), _ when tyvars st ~mp:sg.smp pty <> [] && not (arrow_refined st ~mp:sg.smp pty) && peek_ast st env a = None ->
              (* an argument whose written type is known only once it is walked: walked first, its
                 type variables bound from what it is, then checked *)
              let env, v = go st env a None in
              let env, t = value_term st env a v in
              (match ast_of env t with Some x -> List.iter add (match_tyvars st ~mp:sg.smp ~inv:false pty x) | None -> ());
              let pty = inst_ty pty in
              freeze pty;
              let named = named_of acc in
              check_value st env a
                { ty = pty; tmp = sg.smp; extra = []; scope = List.map (fun (n, s, _) -> (n, s)) named;
                  sub = List.map (fun (n, _, t) -> (n, t)) named; origin = origin i; code = "refine/precondition"; top = false;
                  pty = Some ty; vars = vars_at st ~mp:sg.smp pty ty }
                v;
              let env, t, aty = at_spec_ty st env a ~pty:ty ~mp:sg.smp pty t in
              (env, acc @ [ ((pn, pty), Option.value aty ~default:a.ty, a, t) ])
          | Some (a : Tast.expr), _ ->
              freeze pty;
              if arrow_refined st ~mp:sg.smp pty then (
                let named = named_of acc in
                let outer = (List.map (fun (n, s, _) -> (n, s)) named, List.map (fun (n, _, t) -> (n, t)) named) in
                arrow_value st env ~outer a pty sg.smp ~origin:(origin i);
                let env, v = result st env a ~source:Inferred () in
                let env, t = value_term st env a v in
                (env, acc @ [ ((pn, pty), a.ty, a, t) ]))
              else
                let named = named_of acc in
                let sp =
                  Some
                    { ty = pty; tmp = sg.smp; extra = []; scope = List.map (fun (n, s, _) -> (n, s)) named;
                      sub = List.map (fun (n, _, t) -> (n, t)) named; origin = origin i; code = "refine/precondition"; top = false;
                      pty = Some ty; vars = vars_at st ~mp:sg.smp pty ty }
                in
                let env, v = go st env a sp in
                let env, t = value_term st env a v in
                (* an argument of another sort than the parameter's is a fresh value of the parameter's *)
                let env, t, aty = at_spec_ty st env a ~pty:ty ~mp:sg.smp pty t in
                (env, acc @ [ ((pn, pty), Option.value aty ~default:a.ty, a, t) ]))
        (env, []) (List.combine sg.sparams ptys)
    in
    let named = named_of vals in
    let scope = List.map (fun (n, s, _) -> (n, s)) named and sub = List.map (fun (n, _, t) -> (n, t)) named in
    let sg = { sg with sret = inst_ty sg.sret } in
    List.iteri
      (fun i ((_, pty), ty, (a : Tast.expr), t) ->
        if not (arrow_refined st ~mp:sg.smp pty) then
          let preds = preds_of st.ctx ~mp:sg.smp pty in
          let expected = expected_text ty (List.filter (fun (b, _, _) -> inv_of st.ctx b = None) preds) in
          List.iter
            (fun pr ->
              match inst st ~scope ~sub t (sort_of ty) pr with
              | Some goal ->
                  let origin, code = origin_of st.ctx pr ~origin:(origin i) ~code:"refine/precondition" in
                  oblige st env ~span:a.loc ~path:a.path ~site:(e.loc, e.path) ~origin ~code ?expected ?actual:(actual env t) goal
              | None -> ())
            preds)
      vals;
    List.iter
      (fun r ->
        match parse st ~mp:sg.smp ~binders:scope r with
        | Some q ->
            oblige st env ~span:e.loc ~path:e.path ~origin:(Printf.sprintf (if Tast.is_lemma_call e then "precondition of lemma `%s`" else "precondition of `%s`") sg.sname) ~code:"refine/precondition"
              (subst sub q)
        | None -> ())
      sg.srequires;
    let full = List.length given = n in
    (if full && List.mem (e.loc, e.path) st.rec_sites then
       match (st.dec, sg.sdecreases) with
       | Some d, Some dc -> (
           match parse_term st ~mp:sg.smp ~binders:scope dc with
           | Some d' ->
               (* 04 §2 rule 2: the callee's measure at the arguments is non-negative and below the
                  caller's, under this call's path condition; nothing is obliged on entry *)
               let d' = subst_term sub d' in
               let origin = Printf.sprintf "decreases at the call to `%s`" sg.sname in
               oblige st env ~span:e.loc ~path:e.path ~origin ~code:"refine/decreases" (Le (Num 0, d'));
               oblige st env ~span:e.loc ~path:e.path ~origin ~code:"refine/decreases" (Lt (d', d))
           | None -> ())
       | _ -> ());
    (* a measured member used as a value or partially applied: its calls happen where no argument is
       known, so the decreases order cannot be checked there *)
    (if (not full) && List.mem (e.loc, e.path) st.rec_sites && st.dec <> None && sg.sdecreases <> None then
       oblige st env ~span:e.loc ~path:e.path
         ~origin:(Printf.sprintf "decreases at `%s` used as a value or partially applied (its calls are not checked)" sg.sname)
         ~code:"refine/decreases" False);
    if full && extra = [] then (
      if not (List.mem sg.sname st.callees) then (
        st.callees <- sg.sname :: st.callees;
        let params = List.map (fun ((pn, pty), ty, _, _) -> (Ast.arg_name pn, pty, sort_of ty)) vals in
        st.tmpls <-
          List.rev_append
            (sig_templates st ~mp:sg.smp ~params ~ret:(sg.sret, sort_of e.ty) ~requires:sg.srequires ~ensures:sg.sensures)
            st.tmpls);
      (* a result whose written type is a type variable of the callee: its instantiation is a κ fed
         by the arguments at that type (06 §4.3, §7.3); one inside another argument type is unknown *)
      let poly =
        match split st.ctx ~mp:sg.smp 0 sg.sret with
        | _, TVar a, _ when find_type st.ctx sg.smp [] a = None ->
            let k = kplace st env ~binder:(kformal st) ~sort:(sort_of e.ty) (e.loc, e.path) in
            List.iter
              (fun ((_, pty), _, (at : Tast.expr), t) ->
                match split st.ctx ~mp:sg.smp 0 pty with
                | _, TVar b, _ when b = a && sort_of at.ty <> sort_of e.ty -> kclause st k ~hyps:[] None  (* across sorts: forgotten *)
                | _, TVar b, _ when b = a -> kclause st k ~hyps:(List.rev env.hyps) ~cfacts:(List.rev env.cfacts) (Some [ t ])
                | _, s, _ when mentions [ a ] s -> kclause st k ~hyps:[] None
                | _ -> ())
              vals;
            [ k ]
        | _ -> []
      in
      let s = sort_of e.ty in
      (* the callee's result facts are about a value of its result sort: none for a call typed at another *)
      let same = not (cross (sort_of rty) s) in
      let facts v =
        (if same then
           List.filter_map (inst st ~scope ~sub v s) (preds_of st.ctx ~mp:sg.smp sg.sret)
           @ List.filter_map (fun en -> inst st ~scope ~sub v s ("result", en, sg.smp)) sg.sensures
         else [])
        @ List.map (fun k -> kapp k [ v ]) poly
      in
      result st env e ?hint ~facts ~source:(Callee sg.sname) ~ast:(sg.sret, sg.smp) ~asub:{ ascope = scope; asub = sub } ())
    else generic st env ?hint ~callee:sg.sname e None extra

(* ---------- entry points ---------- *)

let new_st ctx ~fname ~rec_sites ~dec ~budget =
  { ctx; fname; obls = []; ks = []; kcl = []; tmpls = []; callees = []; shown_as = Hashtbl.create 16; srcs = Hashtbl.create 16; names = Hashtbl.create 16; counter = 0; used = Hashtbl.create 16; decls = []; hinted = None; lazies = Hashtbl.create 4;
    lazy_id = 0; rec_sites; annotating = []; dec; budget; abstracts = [] }

let empty_env mp = { binders = []; names = []; hyps = []; cfacts = []; asts = []; asubs = []; lams = []; tuples = []; mp }

(* The κs of a function, in creation order, with their clauses (a κ nothing flows into is fed an
   unknown value: [true]), the templates of Q from the signatures (the function's own, then its
   direct callees' in order of first call) and the module's qualifiers, and the final sorts. *)
let finish_ks st own mp =
  let tmpls = own @ List.rev st.tmpls @ List.filter_map (fun (qm, t) -> if qm = mp then Some t else None) st.ctx.quals in
  List.rev_map
    (fun k ->
      let cls = List.rev (List.filter_map (fun (kv, c) -> if kv = k.kvar then Some c else None) st.kcl) in
      let cls = if cls = [] then [ { chyps = []; chead = None; cfacts = [] } ] else cls in
      { k with ktemplates = tmpls; kclauses = cls; kdecls = st.decls })
    st.ks

let check_fn ctx ?(mp = []) ?group (fn : Tast.fn) =
  let group = Option.value group ~default:[ fn ] in
  let sg = sig_of mp fn in
  let has_dec (g : Tast.fn) = List.exists (function Ast.Decreases _ -> true | _ -> false) g.attrs in
  let rec_sites =
    if List.exists has_dec group then
      let g = List.mapi (fun i (f : Tast.fn) -> (f.name, (i, List.length f.params))) group in
      List.map (fun (c : Total.call) -> c.site) (Total.calls ~group:g ~params:(List.map fst fn.params) fn.body)
    else []
  in
  let budget = List.find_map (function Ast.Budget n -> Some n | _ -> None) fn.attrs in
  let scope = List.map (fun (n, t) -> (n, sort_of t)) fn.params in
  let dec0 = Option.bind sg.sdecreases (fun d -> Some d) in
  let st0 = new_st ctx ~fname:fn.name ~rec_sites:[] ~dec:None ~budget in
  let dec = Option.bind dec0 (parse_term st0 ~mp ~binders:scope) in
  let st = { st0 with rec_sites; dec } in
  st.abstracts <- fn.abstracts;
  (* a fn its module's signature shows: its parameters satisfy the module's invariants wherever their
     types hold the invariant's type (values come from clients, or from the module's own calls,
     which establish them), and so must its result (06 §7.5): the invariants are refinements of
     that type ({!with_invs}) *)
  let invs = if Hashtbl.mem ctx.visible (mp @ [ fn.name ]) then List.filter (fun i -> i.imod = mp) ctx.invs else [] in
  (* the parameters, with their refinements (every parameter in scope, 06 §2.3); an optional
     without a default is its option, one with a default its payload, which every caller path
     establishes: [~x:e] checks [e], [?x:e] the payload, and omission the
     default, checked here, where the earlier parameters are in scope *)
  let sparams = List.map (fun p -> (fst p, vc_param sg.sdefaults p)) sg.sparams in
  let env =
    List.fold_left
      (fun env ((n, t), (pn, pty)) ->
        (match (Ast.lbl_of_name pn, List.assoc_opt n sg.sdefaults) with
        | Optional x, Some d ->
            let sp =
              { ty = pty; tmp = mp; extra = []; scope; sub = []; origin = Printf.sprintf "the default of `?%s` of `%s`" (fst (Mlname.split_mark x)) fn.name;
                code = "refine/postcondition"; top = true; pty = Some t; vars = vars_at st ~mp pty t }
            in
            ignore (go st env d (Some sp))
        | _ -> ());
        claim st n;
        let s = sort_of t in
        let pty = with_invs ctx ~mp invs pty in
        let facts = List.filter_map (inst st ~scope ~sub:[] (Var n) s) (preds_of ctx ~mp pty) in
        let env = bind st env ~name:n ~shown:n ~ty:t ~sort:s ~facts ~source:Declared ~ast:(pty, mp) ~user:true () in
        { env with names = (n, L n) :: env.names })
      (empty_env mp) (List.combine fn.params sparams)
  in
  let env = List.fold_left (fun env r -> match parse st ~mp ~binders:scope r with Some q -> add_hyp env q | None -> env) env sg.srequires in
  let extra = List.map (fun en -> ("result", en, mp)) sg.sensures in
  let sp =
    Some { ty = with_invs ctx ~mp invs fn.rret; tmp = mp; extra; scope; sub = []; origin = Printf.sprintf (if Tast.is_lemma fn then "postcondition of lemma `%s`" else "postcondition of `%s`") fn.name; code = "refine/postcondition"; top = true; pty = Some fn.ret;
           vars = vars_at st ~mp fn.rret fn.ret }
  in
  ignore (go st env fn.body sp);
  let own =
    sig_templates st ~mp
      ~params:(List.map2 (fun (n, t) (_, pty) -> (Some n, pty, sort_of t)) fn.params sparams)
      ~ret:(fn.rret, sort_of fn.ret) ~requires:sg.srequires ~ensures:sg.sensures
  in
  let ks = finish_ks st own mp in
  probe_done ks ~defs:(st_defs st) ~srcs:(st_srcs st) ~names:(Hashtbl.fold (fun k v acc -> (k, v) :: acc) st.names []);
  (List.rev st.obls, ks)

let check_val ctx ?(mp = []) ~name ty body =
  let st = new_st ctx ~fname:name ~rec_sites:[] ~dec:None ~budget:None in
  let sp =
    let invs = if Hashtbl.mem ctx.visible (mp @ [ name ]) then List.filter (fun i -> i.imod = mp) ctx.invs else [] in
    Some { ty = with_invs ctx ~mp invs ty; tmp = mp; extra = []; scope = []; sub = []; origin = Printf.sprintf "postcondition of `%s`" name; code = "refine/postcondition"; top = true; pty = None; vars = [] }
  in
  ignore (go st (empty_env mp) body sp);
  let ks = finish_ks st [] mp in
  probe_done ks ~defs:(st_defs st) ~srcs:(st_srcs st) ~names:(Hashtbl.fold (fun k v acc -> (k, v) :: acc) st.names []);
  (List.rev st.obls, ks)

(* A [(property ..)] body (06 §4.4): checked like a test body, its arguments
   bound as unknown values of the generators' element types; the generators are code too. *)
let check_property ctx ?(mp = []) ~name (binds : (string * Tast.expr) list) body =
  let st = new_st ctx ~fname:name ~rec_sites:[] ~dec:None ~budget:None in
  let env =
    List.fold_left
      (fun env (x, (g : Tast.expr)) ->
        let env, _ = go st env g None in
        let ty = match Ty.repr g.ty with TCon (_, [ el ]) -> el | t -> t in
        let n = fresh_logic st x in
        let env = bind st env ~name:n ~shown:x ~ty ~sort:(sort_of ty) ~source:Declared ~user:true () in
        { env with names = (x, L n) :: env.names })
      (empty_env mp) binds
  in
  ignore (go st env body None);
  let ks = finish_ks st [] mp in
  probe_done ks ~defs:(st_defs st) ~srcs:(st_srcs st) ~names:(Hashtbl.fold (fun k v acc -> (k, v) :: acc) st.names []);
  (List.rev st.obls, ks)

(* ---------- signatures (06 §7.5) ---------- *)

let at_expr ty (loc, path) = { Tast.e = Lit LUnit; ty; loc; path }

(* The definition [have] of arrow type [fty] is a refined subtype of the signature's [want] (06 §7): for
   parameters named as the definition names them that satisfy the signature's parameter refinements and
   requires (and the module's invariants [invs]), the definition's parameter refinements and requires
   hold (contravariance), and its result refinement and ensures imply the signature's (covariance);
   refinements inside the types likewise ({!deep_sub}). Named-argument dependencies are substituted on
   each side. Every goal is [refine/violated]. *)
let sub_arrow ctx ~mp ~origin ~at ~fty ~invs ~(want : sigt) ~(have : sigt) =
  let st = new_st ctx ~fname:origin ~rec_sites:[] ~dec:None ~budget:None in
  let n = List.length have.sparams in
  let ptys, rty = arrow_params fty n in
  if List.length want.sparams <> n || List.length ptys <> n then []
  else
    let span, path = at in
    let env, xs =
      List.fold_left
        (fun (env, xs) ((pn, _), ty) ->
          let x = match Ast.arg_name pn with Some x -> fresh_logic st x | None -> fresh_tmp st in
          let s = sort_of ty in
          (bind st env ~name:x ~shown:x ~ty ~sort:s ~source:Declared ~user:true (), xs @ [ (x, s, ty) ]))
        (empty_env mp, []) (List.combine have.sparams ptys)
    in
    (* an optional is compared by its payload on both sides, by position *)
    let named (sg : sigt) = List.filter_map (fun ((pn, _), (x, s, _)) -> Option.map (fun p -> (p, s, x)) pn) (List.combine (unlabel sg.sparams) xs) in
    let wn = named want and hn = named have in
    let scope_of l = List.map (fun (p, s, _) -> (p, s)) l and sub_of l = List.map (fun (p, _, x) -> (p, Var x)) l in
    let spec_for (sg : sigt) l ty =
      { ty; tmp = sg.smp; extra = []; scope = scope_of l; sub = sub_of l; origin; code = "refine/violated"; top = true; pty = None; vars = [] }
    in
    let facts (sg : sigt) l t s ty = List.filter_map (inst st ~quiet:true ~scope:(scope_of l) ~sub:(sub_of l) t s) (preds_of ctx ~mp:sg.smp ty) in
    let goal env l t s ty pr =
      match inst st ~scope:(scope_of l) ~sub:(sub_of l) t s pr with
      | Some g -> oblige st env ~span ~path ~origin ~code:"refine/violated" ?expected:(expected_text ty [ pr ]) g
      | None -> ()
    in
    let goal_contract env (sg : sigt) l p =
      match parse st ~mp:sg.smp ~binders:(scope_of l) p with
      | Some q -> oblige st env ~span ~path ~origin ~code:"refine/violated" (subst (sub_of l) q)
      | None -> ()
    in
    (* what callers establish: the signature's parameter refinements, requires and invariants *)
    let env =
      List.fold_left2
        (fun env (_, wty) (x, s, _) ->
          List.fold_left add_hyp env
            (facts want wn (Var x) s (with_invs ctx ~mp:want.smp invs wty)))
        env want.sparams xs
    in
    let env =
      List.fold_left
        (fun env r ->
          match parse st ~quiet:true ~mp:want.smp ~binders:(scope_of wn) r with Some q -> add_hyp env (subst (sub_of wn) q) | None -> env)
        env want.srequires
    in
    (* what the definition assumes of its parameters *)
    List.iter2
      (fun ((_, hty), (_, wty)) (x, s, ty) ->
        List.iter (goal env hn (Var x) s ty) (preds_of ctx ~mp:have.smp hty);
        if deep ctx ~mp:have.smp hty || deep ctx ~mp:want.smp wty then
          deep_sub st env ~value:(Var x) ~asub:{ ascope = scope_of wn; asub = sub_of wn } ~actual:(Some (wty, want.smp))
            ~expected:(hty, have.smp) ~ty (at_expr ty at) (spec_for have hn hty))
      (List.combine have.sparams want.sparams) xs;
    List.iter (goal_contract env have hn) have.srequires;
    (* what the definition promises of its result *)
    let s = sort_of rty in
    let r = fresh_logic st "result" in
    let env = bind st env ~name:r ~shown:"result" ~ty:rty ~sort:s ~source:Declared ~user:false () in
    let ens (sg : sigt) l en = inst st ~quiet:true ~scope:(scope_of l) ~sub:(sub_of l) (Var r) s ("result", en, sg.smp) in
    let env = List.fold_left add_hyp env (facts have hn (Var r) s have.sret @ List.filter_map (ens have hn) have.sensures) in
    List.iter (goal env wn (Var r) s rty) (preds_of ctx ~mp:want.smp want.sret);
    List.iter
      (fun en ->
        match inst st ~scope:(scope_of wn) ~sub:(sub_of wn) (Var r) s ("result", en, want.smp) with
        | Some g -> oblige st env ~span ~path ~origin ~code:"refine/violated" g
        | None -> ())
      want.sensures;
    if deep ctx ~mp:have.smp have.sret || deep ctx ~mp:want.smp want.sret then
      deep_sub st env ~value:(Var r) ~asub:{ ascope = scope_of hn; asub = sub_of hn } ~actual:(Some (have.sret, have.smp))
        ~expected:(want.sret, want.smp) ~ty:rty (at_expr rty at) (spec_for want wn want.sret);
    List.rev st.obls

(* A val of type [ty] written [have] against the signature's [want] (covariant). *)
let sub_ty ctx ~mp ~origin ~at ~ty ~want:(wty, wmp) ~have:(hty, hmp) =
  let st = new_st ctx ~fname:origin ~rec_sites:[] ~dec:None ~budget:None in
  let span, path = at in
  let s = sort_of ty in
  let v = fresh_logic st "v" in
  let env = bind st (empty_env mp) ~name:v ~shown:v ~ty ~sort:s ~source:Declared ~user:true () in
  let env = List.fold_left add_hyp env (List.filter_map (inst st ~quiet:true ~scope:[] ~sub:[] (Var v) s) (preds_of ctx ~mp:hmp hty)) in
  List.iter
    (fun pr ->
      match inst st ~scope:[] ~sub:[] (Var v) s pr with
      | Some goal -> oblige st env ~span ~path ~origin ~code:"refine/violated" ?expected:(expected_text ty [ pr ]) goal
      | None -> ())
    (preds_of ctx ~mp:wmp wty);
  if deep ctx ~mp:hmp hty || deep ctx ~mp:wmp wty then
    deep_sub st env ~value:(Var v) ~actual:(Some (hty, hmp)) ~expected:(wty, wmp) ~ty (at_expr ty at)
      { ty = wty; tmp = wmp; extra = []; scope = []; sub = []; origin; code = "refine/violated"; top = true; pty = None; vars = [] };
  List.rev st.obls

type def = Def_fn of sigt * Ty.t * (Loc.span * int list) | Def_val of Ast.ty * string list * Ty.t * (Loc.span * int list)

(* the definition's arrow is labelled, an optional's component its payload *)
let def_arrow = Tast.fn_arrow

(* The definition of [v] in the body of module [mp]: a fn (or a val of arrow type) as a callee
   signature with its program type, else a val's written type; and where it is. *)
let definition mp (body : Tast.top list) v =
  List.find_map
    (function
      | Tast.TFn fs ->
          List.find_map
            (fun (f : Tast.fn) ->
              if f.name = v then Some (Def_fn (sig_of mp f, def_arrow f, (f.body.loc, f.body.path))) else None)
            fs
      | TVal { name; ty; rty; body; _ } when name = v -> (
          match sigt_of_written ~mp ~qual:(mp @ [ v ]) v rty with
          | Some sg -> Some (Def_fn (sg, ty, (body.loc, body.path)))
          | None ->
              (* a literal body is known exactly (selfification, 06 §4.3) *)
              let rty =
                match body.e with
                | Lit (LInt n) -> Ast.TRefine ("%self", rty, slist [ ident "="; ident "%self"; atom Int (string_of_int n) ])
                | Lit (LBool b) -> Ast.TRefine ("%self", rty, slist [ ident "<=>"; ident "%self"; atom Bool (string_of_bool b) ])
                | _ -> rty
              in
              Some (Def_val (rty, mp, ty, (body.loc, body.path))))
      | _ -> None)
    body

(* Every val of the signature [items], read in module [smp], against [def] of it, per val (06 §7);
   [at] overrides where the diagnostics point (else the sig val item). *)
let against ctx ~smp ?at ~origin ~invs (items : Tast.sig_item list) def =
  List.concat_map
    (function
      | Tast.SigVal (v, _, { wty = w; wsite; _ }) -> (
          (* at the application for a functor argument, else at the sig val item *)
          let where a = match at with Some a -> a | None -> if fst wsite = Loc.dummy then a else wsite in
          match (def v, sig_arrow ctx ~mp:smp ~qual:[] v w) with
          | Some (Def_fn (have, fty, a)), Some want -> sub_arrow ctx ~mp:have.smp ~origin:(origin v) ~at:(where a) ~fty ~invs ~want ~have
          | Some (Def_val (rty, hmp, ty, a)), None -> sub_ty ctx ~mp:hmp ~origin:(origin v) ~at:(where a) ~ty ~want:(w, smp) ~have:(rty, hmp)
          | _ -> [])
      | _ -> [])
    items

(* Where an invariant's type occurs in the written type [t] of a sig val, read in module [mp], at a
   position no proof reaches: under an arrow, through an alias, under a parameter that is not covariant,
   or as a polymorphic instance of its type constructor. The val's own parameters and result are proof
   points; everything covariant below them too. *)
let inv_unsupported ctx ~mp (invs : inv list) (t : Ast.ty) : (inv * string) list =
  let st = new_st ctx ~fname:"" ~rec_sites:[] ~dec:None ~budget:None in
  let hits t = let s = strip t in List.filter (fun i -> s = i.iwty) invs in
  let rec mentions i t =
    strip t = i.iwty
    ||
    match (t : Ast.ty) with
    | TRefine (_, b, _) | TSendable b -> mentions i b
    | TName (_, _, a) -> List.exists (mentions i) a
    | TTuple ts -> List.exists (mentions i) ts
    | TArrow (a, r) -> List.exists (fun (_, x) -> mentions i x) a || mentions i r
    | TResult (x, RowType e) -> mentions i x || mentions i e
    | TResult (x, Row _) -> mentions i x
    | TVar _ -> false
  in
  let rec text (t : Ast.ty) =
    match t with
    | TVar v -> v
    | TName (p, n, []) -> String.concat "." (p @ [ n ])
    | TName (p, n, a) -> "(" ^ String.concat " " (String.concat "." (p @ [ n ]) :: List.map text a) ^ ")"
    | TRefine (_, b, _) -> text b
    | _ -> "…"
  in
  let tyvar = function Ast.TVar v -> String.length v = 1 && find_type ctx mp [] v = None | _ -> false in
  let head = function Ast.TName (p, n, a) -> Some (p, n, List.length a) | _ -> None in
  let rec walk bad (t : Ast.ty) =
    match t with
    | TRefine (_, b, _) | TSendable b -> walk bad b
    | _ when hits t <> [] -> ( match bad with Some d -> List.map (fun i -> (i, d)) (hits t) | None -> [])
    | TVar n | TName (_, n, _) -> (
        let path, args = match t with TName (p, _, a) -> (p, a) | _ -> ([], []) in
        let poly =
          List.filter_map
            (fun i ->
              if head t <> None && head t = head i.iwty && List.exists tyvar args then
                Some (i, Printf.sprintf "a polymorphic instance `%s`" (text t))
              else None)
            invs
        in
        match find_type ctx mp path n with
        | Some { decl = { tdef = Alias body; tparams; _ }; _ } ->
            let body = if List.length tparams = List.length args then subst_ast (List.combine tparams args) body else body in
            poly @ List.map (fun i -> (i, Printf.sprintf "through the alias `%s`" n)) (List.filter (fun i -> mentions i body) invs)
        | _ ->
            let vs = variances st t mp (List.length args) in
            poly
            @ List.concat
                (List.map2
                   (fun v x -> walk (if v = Variance.Inv then Some (Printf.sprintf "under a parameter of `%s` that is not covariant" n) else bad) x)
                   vs args))
    | TTuple ts -> List.concat_map (walk bad) ts
    | TResult (x, RowType e) -> walk bad x @ walk bad e
    | TResult (x, Row _) -> walk bad x
    | TArrow (ps, r) -> List.concat_map (walk (Some "under an arrow type")) (List.map snd ps @ [ r ])
  in
  match t with TArrow (ps, r) -> List.concat_map (walk None) (List.map snd ps @ [ r ]) | t -> walk None t

let check_sig ctx ?(mp = []) (t : Tast.top) =
  match t with
  | TModule { name; sg = Some items; body; _ } | TFunctor { name; sg = Some items; body; _ } ->
      let m = mp @ [ name ] in
      let invs = List.filter (fun i -> i.imod = m) ctx.invs in
      if invs <> [] then
        List.iter
          (function
            | Tast.SigVal (v, _, { wty; wsite = loc, path; _ }) ->
                List.iter
                  (fun (i, where) ->
                    report ctx
                      (Diag.make ~code:"refine/unsupported" ~span:loc ~path
                         ~fixes:[ { Diag.title = "give the val a type that holds the invariant's type only where it is produced or consumed directly"; applicability = Hint; kind = None; cls = Local; edits = [] } ]
                         (Printf.sprintf "invariant type `%s` occurs in a position the checker cannot prove (%s) in the type of `%s`" i.ishown where v)))
                  (List.sort_uniq compare (inv_unsupported ctx ~mp:m invs wty))
            | _ -> ())
          items;
      against ctx ~smp:m
        ~origin:(fun v -> Printf.sprintf "signature of `%s`" (String.concat "." (m @ [ v ])))
        ~invs:(List.filter (fun i -> i.imod = m) ctx.invs) items (definition m body)
  | TModuleApp { functor_ = fp, fname; arg = ap, aname; site; _ } -> (
      let find mp p = Option.bind (resolve_module ctx.mods mp p) (fun p -> Option.map (fun t -> (p, t)) (Option.join (List.assoc_opt p ctx.mods))) in
      let origin _ = Printf.sprintf "argument `%s` of functor `%s`" (String.concat "." (ap @ [ aname ])) (String.concat "." (fp @ [ fname ])) in
      (* the argument as the functor sees it: a module through its signature when it has one, else its
         body; a functor application through its functor's result signature, else the functor's body; a
         parameter of an enclosing functor through the parameter's signature. Nothing known is never
         silently accepted. *)
      let of_items smp items v =
        List.find_map
          (function
            | Tast.SigVal (n, (sch : Ty.scheme), { wty = w; wsite; _ }) when n = v -> (
                match sig_arrow ctx ~mp:smp ~qual:(smp @ [ v ]) v w with
                | Some sg -> Some (Def_fn (sg, sch.body, wsite))
                | None -> Some (Def_val (w, smp, sch.body, wsite)))
            | _ -> None)
          items
      in
      let module_def apath (t : Tast.top) =
        match t with
        | TModule { sg; body; _ } ->
            Some
              (fun v ->
                match (sg, definition apath body v) with
                | Some items, Some d -> (
                    match (List.find_map (function Tast.SigVal (n, _, { wty = w; _ }) when n = v -> Some w | _ -> None) items, d) with
                    | Some w, Def_fn (_, fty, a) -> Option.map (fun sg -> Def_fn (sg, fty, a)) (sig_arrow ctx ~mp:apath ~qual:(apath @ [ v ]) v w)
                    | Some w, Def_val (_, hmp, ty, a) -> Some (Def_val (w, hmp, ty, a))
                    | None, _ -> None)
                | None, d -> d
                | Some _, None -> None)
        | TModuleApp { functor_ = gp, gname; _ } -> (
            let amp = match List.rev apath with _ :: r -> List.rev r | [] -> [] in
            match find amp (gp @ [ gname ]) with
            | Some (gpath, TFunctor { sg = Some items; _ }) -> Some (of_items gpath items)
            | Some (gpath, TFunctor { sg = None; body; _ }) -> Some (definition gpath body)
            | _ -> None)
        | _ -> None
      in
      (* the innermost scope that binds the argument's name: a module, or a functor's parameter *)
      let arg_def =
        List.find_map
          (fun k ->
            let pre = List.filteri (fun i _ -> i < k) mp in
            match Option.join (List.assoc_opt (pre @ ap @ [ aname ]) ctx.mods) with
            | Some t -> Some (module_def (pre @ ap @ [ aname ]) t)
            | None -> (
                match (ap, Option.join (List.assoc_opt pre ctx.mods)) with
                | [], Some (TFunctor { params; _ }) -> (
                    match List.find_opt (fun (x, _, _) -> x = aname) params with
                    | Some (_, _, items) -> Some (Some (of_items (pre @ [ aname ]) items))
                    | None -> None)
                | _ -> None))
          (List.rev (List.init (List.length mp + 1) Fun.id))
      in
      let unsupported why =
        report ctx
          (Diag.make ~code:"refine/unsupported" ~span:(fst site) ~path:(snd site)
             (Printf.sprintf "the argument `%s` of functor `%s` cannot be checked against the parameter's refined signature: %s"
                (String.concat "." (ap @ [ aname ])) (String.concat "." (fp @ [ fname ])) why));
        []
      in
      match find mp (fp @ [ fname ]) with
      | Some (fpath, TFunctor { params = [ (_, _, pitems) ]; _ }) -> (
          let refined = List.exists (function Tast.SigVal (_, _, { wty; _ }) -> has_refinement ctx ~mp:fpath wty | _ -> false) pitems in
          match Option.join arg_def with
          | Some def -> against ctx ~smp:fpath ~at:site ~origin ~invs:[] pitems def
          | None -> if refined then unsupported "its signature is not known" else [])
      | _ -> [])
  | _ -> []

(* A refined file-level [sig] (the file's first form, 03 §2.4) against the file, per val, like a
   module's (06 §7.5). *)
let check_file_sig ctx (file : Tast.file) =
  match file.file_sig with
  | None -> []
  | Some items ->
      let invs = List.filter (fun i -> i.imod = []) ctx.invs in
      against ctx ~smp:[] ~origin:(fun v -> Printf.sprintf "signature of `%s`" v) ~invs items (definition [] file.tops)

(* ---------- refined .nli items ---------- *)

let check_nli ctx (file : Tast.file) =
  let parse binders (p : Sexp.t) =
    match Pred.parse { (scope ctx []) with binders } (resolve_atoms ctx ~binders p) with Ok _ -> () | Error d -> report ctx d
  in
  let rec check named (t : Ast.ty) s = match t with TRefine (v, b, p) -> parse ((v, s) :: named) p; check named b s | _ -> () in
  let rec split (t : Ty.t) n =
    if n = 0 then ([], t) else match Ty.repr t with TArrow (_, a, b) -> let xs, r = split b (n - 1) in (a :: xs, r) | _ -> ([], t)
  in
  List.iter
    (fun (r : Env.refined) ->
      match r.rty with
      | TArrow (ps, ret) ->
          let tys, rt = split r.rprog (List.length ps) in
          if List.length tys = List.length ps then
            let named =
              List.fold_left2
                (fun named (pn, pty) ty ->
                  let s = sort_of ty in
                  check named pty s;
                  match Ast.arg_name pn with Some n -> named @ [ (n, s) ] | None -> named)
                [] ps tys
            in
            check named ret (sort_of rt)
      | t -> check [] t (sort_of r.rprog))
    file.nli_refined

(* ---------- GADT declarations ---------- *)

(* A refined GADT constructor argument whose refined type mentions a type variable is
   [refine/unsupported] at the constructor: v0 refines closed argument types only. *)
let gadt_decl_checks ctx (file : Tast.file) =
  let gctor mp (d : Ast.tydecl) (g : Ast.gctor) =
    let vs =
      match Tydefs.find ctx.defs (String.concat "." (mp @ [ d.tname.name ])) with
      | Some { ddef = `Gadt gs; _ } -> Option.value (List.find_map (fun (c, vs, _, _) -> if c = g.gname.name then Some (List.map fst vs) else None) gs) ~default:[]
      | _ -> []
    in
    List.iter
      (fun ((x : Ast.ident), t) ->
        if vs <> [] && refined_open ctx ~mp vs t then
          report ctx
            (Diag.make ~code:"refine/unsupported" ~span:g.gloc ~path:g.gpath
               ~fixes:[ { Diag.title = "drop the refinement, or give the argument a type without type variables"; applicability = Hint; kind = None; cls = Local; edits = [] } ]
               (Printf.sprintf "refined argument `%s` of GADT constructor `%s` mentions a type variable; v0 refines closed argument types only" x.name g.gname.name)))
      g.gargs
  in
  let rec walk mp (ts : Tast.top list) =
    List.iter
      (function
        | Tast.TType ds -> List.iter (fun (d : Ast.tydecl) -> match d.tdef with Gadt gs -> List.iter (gctor mp d) gs | _ -> ()) ds
        | TModule { name; body; _ } | TFunctor { name; body; _ } -> walk (mp @ [ name ]) body
        | _ -> ())
      ts
  in
  walk [] file.tops
