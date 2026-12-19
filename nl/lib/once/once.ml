(* The Once pass: at most one use of a once value on every control path, with the once/*
   diagnostics. See once.mli. *)

open Tast

(* ---------- states ---------- *)

type site = Loc.span * int list

(* a binder's state on one path: [Maybe (consumed, missed)] after a join where some path consumed
   it (at [consumed]) and the path starting at [missed] did not *)
type state = Live | Consumed of site | Maybe of site * site

module IM = Map.Make (Int)

(* [None]: an unreachable path (it ended in todo or unreachable) *)
type states = state IM.t option

type binder = {
  uid : int;
  ml : string;
  name : string;  (* as messages print it *)
  bsite : site;
  mutable once : bool option;  (* None: decided by the type of its first occurrence *)
  borrowed : bool;  (* a (borrow x) parameter of the fn being walked *)
  bdepth : int;  (* the closure nesting it is bound at *)
  drop_ok : bool;  (* a _-prefixed name: an explicit drop *)
  mutable lpoly : (int list * Ty.t) option;
      (* a local binding Infer generalised (let-bound lambda or alias, letrec member): the ids it
         quantifies and its type (a once type may not instantiate them) *)
}

type gst = {
  decl : Ty.path -> bool;
  uvals : (site, Env.value_info) Hashtbl.t;
  typedefs : (Ty.path, typedef) Hashtbl.t;
  ptypes : (string * site, Ty.t) Hashtbl.t;  (* Tast.file.pat_types by binder name and site *)
  fbinders : (string * int, site) Hashtbl.t;
      (* Tast.file.binders by name and top-level form index (the first path index), in source order
         ([find_all] reversed): a lookup sees one form's binders, never the file's *)
  letgen : (site, expr * int list) Hashtbl.t;  (* Tast.file.let_gen by node site; the node decides (physical identity) *)
  arities : (string list, int * bool) Hashtbl.t;  (* each user fn's declared parameter count and whether its written result is an arrow, by its value path *)
  annots : (site, Ast.ty) Hashtbl.t;
  once_paths : Ty.path list;
  mutable out : Diag.t list;
  seen : (string * int list * string, unit) Hashtbl.t;
}

type ctx = {
  g : gst;
  scope : (string * binder) list;
  depth : int;
  eta : bool;  (* inside a compiler eta-expansion: a capture is a partial application *)
  guard : bool;  (* inside a match guard: a borrow context (R-guard) *)
  spec : bool;  (* inside a specification term: reads are not uses, a consume is refused *)
  affine : Ty.tv ref list;  (* the cells of the enclosing fn's (affine ..) names *)
  anames : string list;  (* those names *)
  callee : string option;  (* the eta-expanded callee, for once/partial messages *)
}

let counter = ref 0

let fresh () =
  incr counter;
  !counter

let hint title = { Diag.title; applicability = Hint; kind = None; cls = Local; edits = [] }
let lc ((s : Loc.span), _) = Printf.sprintf "%d:%d" s.start.line s.start.col
let site_of (e : expr) : site = (e.loc, e.path)
let parent = Mode.parent
let is_prefix = Mode.is_prefix
let clip = Nli.clip

let report g ?(secondary = []) ?(fixes = []) ~code ((span, path) : site) msg =
  let key = (code, path, msg) in
  if not (Hashtbl.mem g.seen key) then (
    Hashtbl.add g.seen key ();
    g.out <- Diag.make ~code ~span ~path ~secondary ~fixes msg :: g.out)

let once_ty ctx t = Ty.once ~decl:ctx.g.decl ~affine:(fun r -> List.memq r ctx.affine) t
let ty_text t = clip 60 (Ty.to_string t)

(* ---------- binders ---------- *)

let base ml = fst (Mlname.split_mark ml)

let find_site g ~at ml : site option =
  match at with
  | [] -> None
  | top :: _ -> List.find_opt (fun (_, p) -> is_prefix at p) (List.rev (Hashtbl.find_all g.fbinders (ml, top)))

(* the type Infer checked the pattern variable [ml] bound under [at] at: a
   constructor payload whose type the pass cannot rebuild (a prelude or imported variant) *)
let pat_ty g ~at ml = Option.bind (find_site g ~at ml) (fun site -> Hashtbl.find_opt g.ptypes (ml, site))

let or_pat_ty g ~at ml ty = match ty with Some _ -> ty | None -> pat_ty g ~at ml

let bind ctx ?(borrows = []) ~at ~(dflt : site) (xs : (string * Ty.t option) list) =
  let bs =
    List.map
      (fun (ml, ty) ->
        let full = base ml in
        let name = clip 40 full in
        let ty = or_pat_ty ctx.g ~at ml ty in
        {
          uid = fresh (); ml; name; lpoly = None;
          bsite = Option.value (find_site ctx.g ~at ml) ~default:dflt;
          once = Option.map (once_ty ctx) ty;
          borrowed = List.mem full borrows;
          bdepth = ctx.depth;
          drop_ok = String.length full > 0 && full.[0] = '_';
        })
      xs
  in
  ({ ctx with scope = List.fold_left (fun sc b -> (b.ml, b) :: sc) ctx.scope bs }, bs)

let local_binder ctx (e : expr) =
  match e.e with Var { ml; path = []; def = None; nli = None; _ } -> List.assoc_opt ml ctx.scope | _ -> None

(* [b] is tracked: its type is once (decided at its first occurrence when its pattern did not say) *)
let tracked ctx b (e : expr) =
  match b.once with
  | Some x -> x
  | None ->
      let x = once_ty ctx e.ty in
      b.once <- Some x;
      x

let tracked_binder ctx (e : expr) = match local_binder ctx e with Some b when tracked ctx b e -> Some b | _ -> None
let get m b = Option.value (IM.find_opt b.uid m) ~default:Live

(* ---------- uses ---------- *)

let reused ctx b (at : site) st =
  match st with
  | Consumed c ->
      report ctx.g ~code:"once/reused" at ~secondary:[ (fst c, snd c, "consumed here") ]
        ~fixes:[ hint "use the value once on each path; a borrowed observer (borrow ..) reads it without consuming it" ]
        (Printf.sprintf "`%s` was consumed at %s; used again here" b.name (lc c))
  | Maybe (c, _) ->
      report ctx.g ~code:"once/reused" at ~secondary:[ (fst c, snd c, "consumed here on one path") ]
        ~fixes:[ hint "consume it after the branch on every path, or in every arm instead" ]
        (Printf.sprintf "`%s` may already be consumed (arm at %s)" b.name (lc c))
  | Live -> ()

let captured ctx b (at : site) =
  if ctx.eta then
    report ctx.g ~code:"once/partial" at ~secondary:[ (fst b.bsite, snd b.bsite, "bound here") ]
      ~fixes:[ hint "apply every argument at once" ]
      (Printf.sprintf "`%s` is held by a partial application%s, which can run many times" b.name
         (match ctx.callee with Some c -> " of `" ^ clip 40 c ^ "`" | None -> ""))
  else
    report ctx.g ~code:"once/captured" at ~secondary:[ (fst b.bsite, snd b.bsite, "bound here") ]
      ~fixes:[ hint "pass the value to the closure as an argument instead" ]
      (Printf.sprintf "`%s` is captured by a closure, which can run many times" b.name)

let escape ctx b (at : site) =
  report ctx.g ~code:"once/borrow-escape" at ~secondary:[ (fst b.bsite, snd b.bsite, "borrowed parameter") ]
    ~fixes:[ hint "drop (borrow ..) for this parameter to consume it, or only read it here" ]
    (Printf.sprintf "`%s` is borrowed; it may only be read here (a borrowed argument, a field read, a match), not returned, stored or consumed" b.name)

(* a consuming occurrence of the tracked [b] at [e] *)
let consume ctx (s : states) b (e : expr) : states =
  match s with
  | None -> None
  | Some m ->
      if ctx.spec then (
        report ctx.g ~code:"once/guard" (site_of e) ~fixes:[ hint "read it through a borrowed observer in the specification term" ]
          (Printf.sprintf "a specification term may not consume `%s`" b.name);
        s)
      else if ctx.depth > b.bdepth then (
        captured ctx b (site_of e);
        Some (IM.add b.uid (Consumed (site_of e)) m))
      else if ctx.guard then (
        report ctx.g ~code:"once/guard" (site_of e) ~fixes:[ hint "read it in the guard through a borrowed call, and consume it in the arm" ]
          (Printf.sprintf "`%s` is consumed in a match guard; a guard may only read once values" b.name);
        s)
      else if b.borrowed then (
        escape ctx b (site_of e);
        s)
      else
        match get m b with
        | Live -> Some (IM.add b.uid (Consumed (site_of e)) m)
        | Consumed _ as st ->
            reused ctx b (site_of e) st;
            s
        | Maybe _ as st ->
            (* consumed on every path now; the reuse is the one report *)
            reused ctx b (site_of e) st;
            Some (IM.add b.uid (Consumed (site_of e)) m)

(* a read (a borrowed argument, a guard's read): the binder must be unconsumed *)
let read ctx (s : states) b (e : expr) : states =
  match s with
  | None -> None
  | Some m ->
      if ctx.spec then ()
      else if ctx.depth > b.bdepth then captured ctx b (site_of e)
      else if not b.borrowed then reused ctx b (site_of e) (get m b);
      s

(* ---------- joins and scope ends ---------- *)

let join (branches : (site * states) list) : states =
  match List.filter_map (fun (l, s) -> Option.map (fun m -> (l, m)) s) branches with
  | [] -> None
  | live ->
      let keys = List.sort_uniq compare (List.concat_map (fun (_, m) -> List.map fst (IM.bindings m)) live) in
      let one uid =
        let sts = List.map (fun (l, m) -> (l, Option.value (IM.find_opt uid m) ~default:Live)) live in
        if List.for_all (fun (_, s) -> s = Live) sts then None
        else
          match List.find_map (function _, Maybe (c, x) -> Some (Maybe (c, x)) | _ -> None) sts with
          | Some st -> Some st
          | None -> (
              let consumed = List.find_map (function _, Consumed c -> Some c | _ -> None) sts in
              let missed = List.find_map (function l, Live -> Some l | _ -> None) sts in
              match (consumed, missed) with
              | Some c, None -> Some (Consumed c)
              | Some c, Some l -> Some (Maybe (c, l))
              | None, _ -> None)
      in
      Some (List.fold_left (fun acc uid -> match one uid with Some st -> IM.add uid st acc | None -> acc) IM.empty keys)

let dropped_fix name = [ hint (Printf.sprintf "consume `%s`, or bind it to `_` to drop it explicitly" name) ]

(* the end of [bs]'s scope on the path [s] (R-drop) *)
let close ctx (s : states) bs : states =
  match s with
  | None -> None
  | Some m when ctx.spec -> Some (List.fold_left (fun m b -> IM.remove b.uid m) m bs)
  | Some m ->
      List.iter
        (fun b ->
          if b.once = Some true && (not b.borrowed) && not b.drop_ok then
            match get m b with
            | Live ->
                report ctx.g ~code:"once/dropped" b.bsite ~fixes:(dropped_fix b.name)
                  (Printf.sprintf "`%s` is dropped: no path of its scope consumes it; consume it or bind it to `_`" b.name)
            | Maybe (c, l) ->
                report ctx.g ~code:"once/dropped" b.bsite
                  ~secondary:[ (fst l, snd l, "this path does not consume it"); (fst c, snd c, "consumed here on another path") ]
                  ~fixes:(dropped_fix b.name)
                  (Printf.sprintf "`%s` is dropped on the path at %s, which does not consume it; consume it on every path or bind it to `_`" b.name (lc l))
            | Consumed _ -> ())
        bs;
      Some (List.fold_left (fun m b -> IM.remove b.uid m) m bs)

(* the Error path of a [let?] binding at [at]: every owned once binder still live is dropped *)
let error_path ctx (s : states) (at : site) =
  match s with
  | None -> ()
  | Some _ when ctx.spec -> ()
  | Some m ->
      let seen = Hashtbl.create 8 in
      List.iter
        (fun (_, b) ->
          if not (Hashtbl.mem seen b.uid) then (
            Hashtbl.add seen b.uid ();
            if b.bdepth = ctx.depth && b.once = Some true && (not b.borrowed) && not b.drop_ok then
              match get m b with
              | Live | Maybe _ ->
                  report ctx.g ~code:"once/dropped" at ~secondary:[ (fst b.bsite, snd b.bsite, "bound here") ]
                    ~fixes:[ hint (Printf.sprintf "match the result and consume `%s` in both arms, or bind it to `_`" b.name) ]
                    (Printf.sprintf "`%s` is dropped on the Error path of `let?` at %s; match the result and consume `%s` in both arms, or bind it to `_`"
                       (clip 16 b.name) (lc at) (clip 16 b.name))
              | Consumed _ -> ()))
        ctx.scope

(* ---------- types of pattern binders ---------- *)

let subst (td : typedef) args t = if List.length td.dparams = List.length args then Ty.subst (List.combine td.dparams args) t else t

let elem ty = match Option.map Ty.repr ty with Some (Ty.TCon ({ modpath = []; name = "list" }, [ t ])) -> Some t | _ -> None

let ctor_args g (ty : Ty.t option) c row n : Ty.t option list =
  let fit ts =
    if List.length ts = n then List.map Option.some ts else if n = 1 && ts <> [] then [ Some (Ty.TTuple ts) ] else List.init n (fun _ -> None)
  in
  let none = List.init n (fun _ -> None) in
  match Option.map Ty.repr ty with
  | Some (Ty.TRow r) when row -> (
      match List.assoc_opt c (Ty.view_row r).tags with
      | Some (Some p) -> ( match Ty.repr p with Ty.TTuple ts when n > 1 -> fit ts | _ -> fit [ p ])
      | _ -> none)
  | Some (TCon ({ modpath = []; name = "option" }, [ t ])) when c = "Some" -> fit [ t ]
  | Some (TCon ({ modpath = []; name = "result" }, [ a; b ])) -> (
      match c with "Ok" -> fit [ a ] | "Error" -> fit [ b ] | _ -> none)
  | Some (TCon (p, args)) -> (
      match Hashtbl.find_opt g.typedefs p with
      | Some ({ ddef = `Variant cs; _ } as td) -> (
          match List.assoc_opt c cs with Some ts -> fit (List.map (subst td args) ts) | None -> none)
      | _ -> none)
  | _ -> none

let field_ty g (ty : Ty.t option) f =
  match Option.map Ty.repr ty with
  | Some (Ty.TCon (p, args)) -> (
      match Hashtbl.find_opt g.typedefs p with
      | Some ({ ddef = `Record fs; _ } as td) -> List.find_map (fun (n, t, _) -> if n = f then Some (subst td args t) else None) fs
      | _ -> None)
  | _ -> None

let rec pat_binds g (ty : Ty.t option) (p : pat) : (string * Ty.t option) list =
  match p with
  | PWild | PLit _ -> []
  | PVar n -> [ (n, ty) ]
  | PAs (q, n) -> pat_binds g ty q @ [ (n, ty) ]
  | POr (q :: _) -> pat_binds g ty q
  | POr [] -> []
  | PTuple ps -> (
      match Option.map Ty.repr ty with
      | Some (Ty.TTuple ts) when List.length ts = List.length ps -> List.concat (List.map2 (fun t q -> pat_binds g (Some t) q) ts ps)
      | _ -> List.concat_map (pat_binds g None) ps)
  | PList ps -> List.concat_map (pat_binds g (elem ty)) ps
  | PCons (a, b) -> pat_binds g (elem ty) a @ pat_binds g ty b
  | PRecord (fs, _) -> List.map (fun (f, v, _) -> (v, field_ty g ty f)) fs
  | PCtor (c, ps, row, _, _) -> List.concat (List.map2 (pat_binds g) (ctor_args g ty c row (List.length ps)) ps)

(* ---------- containers (at construction sites) ---------- *)

let holder g (p : Ty.path) = not (Ty.once_pass_through p || g.decl p)

(* the type parameters of a once type that its definition puts under a holder (a list field, a
   ref, a mutable field): instantiating one with a once type stores it in a container *)
let held g (td : typedef) =
  let acc = ref [] in
  let rec go under t =
    match Ty.repr t with
    | Ty.TVar { contents = Unbound (id, _) } -> if under && List.mem id td.dparams && not (List.mem id !acc) then acc := id :: !acc
    | TVar _ -> ()
    | TCon (p, args) -> List.iter (go (under || holder g p)) args
    | TTuple ts -> List.iter (go under) ts
    | TArrow (_, a, b) -> go under a; go under b
    | TRow r -> List.iter (fun (_, p) -> Option.iter (go under) p) (Ty.view_row r).tags
  in
  (match td.ddef with
  | `Variant cs -> List.iter (fun (_, ts) -> List.iter (go false) ts) cs
  | `Record fs -> List.iter (fun (_, t, m) -> go m t) fs
  | `Gadt gs -> List.iter (fun (_, _, ts, _) -> List.iter (go false) ts) gs
  | `Alias t -> go false t
  | `Abstract -> ());
  !acc

let in_container ctx (at : site) holder comp = ctx.g.out <- Nli.in_container_diag ~span:(fst at) ~path:(snd at) (holder, comp) :: ctx.g.out

(* a construction [e] of a value from [args] *)
let construct ctx (e : expr) (args : expr list) =
  match Ty.repr e.ty with
  | Ty.TCon (p, targs) when holder ctx.g p -> (
      match List.find_opt (fun (a : expr) -> once_ty ctx a.ty) args with
      | Some a -> in_container ctx (site_of a) (Ty.path_to_string p) (Ty.to_string a.ty)
      | None -> ignore targs)
  | TCon (p, targs) -> (
      match Hashtbl.find_opt ctx.g.typedefs p with
      | Some td when List.length td.dparams = List.length targs -> (
          let hs = held ctx.g td in
          match List.find_opt (fun (id, t) -> List.mem id hs && once_ty ctx t) (List.combine td.dparams targs) with
          | Some (_, t) ->
              report ctx.g ~code:"once/in-container" (site_of e)
                ~fixes:[ hint "instantiate it with a type that is not once, or keep the once value in a field of its own" ]
                (Printf.sprintf "`%s` holds the once type `%s` in a container: the definition of `%s` puts that parameter in one"
                   (ty_text e.ty) (ty_text t) (clip 40 (Ty.path_to_string p)))
          | None -> ())
      | _ -> ())
  | _ -> ()

(* the first holder of the resolved [t] with a once argument (an annotation inside an (affine ..) fn) *)
let rec container ctx t =
  match Ty.repr t with
  | Ty.TCon (p, args) -> (
      match if holder ctx.g p then List.find_opt (once_ty ctx) args else None with
      | Some a -> Some (p, a)
      | None -> List.find_map (container ctx) args)
  | TTuple ts -> List.find_map (container ctx) ts
  | TArrow (_, a, b) -> List.find_map (container ctx) [ a; b ]
  | TRow r -> List.find_map (fun (_, p) -> Option.bind p (container ctx)) (Ty.view_row r).tags
  | TVar _ -> None

(* an annotation in an (affine a) fn's body names [a] as written, but resolves it to a
   fresh variable; the first written head that is neither pass-through nor once and holds an affine
   name, and that name *)
let written_container ctx (w : Ast.ty) =
  let safe path name =
    (path = [] && (name = "option" || name = "result"))
    || (path = [ "Outcome" ] && name = "t")
    || List.exists (fun (p : Ty.path) -> p.name = name && (path = [] || path = p.modpath)) ctx.g.once_paths
  in
  let rec go holder (w : Ast.ty) =
    match w with
    | TVar n -> ( match holder with Some h when List.mem n ctx.anames -> Some (h, n) | _ -> None)
    | TName (path, name, args) ->
        let holder = if holder = None && not (safe path name) then Some (String.concat "." (path @ [ name ])) else holder in
        List.find_map (go holder) args
    | TTuple ws -> List.find_map (go holder) ws
    | TArrow (ps, r) -> List.find_map (go holder) (List.map snd ps @ [ r ])
    | TRefine (_, b, _) | TSendable b -> go holder b
    | TResult (a, _) -> go holder a
  in
  go None w

(* ---------- callees ---------- *)

let callee_info ctx (f : expr) =
  match f.e with
  | Var { nli = Some vi; _ } -> Some vi
  | Var { def = Some _; _ } -> Hashtbl.find_opt ctx.g.uvals (site_of f)
  | _ -> None

(* the nl path of a prelude or imported value occurrence (its [ml] is the OCaml name) *)
let nli_path (vi : Env.value_info) (path : string list) ml =
  match vi.origin with
  | `Import _ when vi.vpath <> [] -> vi.vpath
  | _ -> (
      let ends_with suf l =
        let n = List.length l and k = List.length suf in
        k <= n && List.filteri (fun i _ -> i >= n - k) l = suf
      in
      match Hashtbl.find_all (Lazy.force Mode.prelude_names) ml with
      | [] -> path @ [ ml ]
      | cands -> ( match List.find_opt (fun p -> ends_with path (parent p)) cands with Some p -> p | None -> List.hd (List.rev cands)))

let callee_name (f : expr) =
  match f.e with
  | Var { def = Some p; _ } -> Some (String.concat "." p)
  | Var { ml; path; nli = Some vi; _ } -> Some (String.concat "." (nli_path vi path ml))
  | Var { ml; path; _ } -> Some (String.concat "." (path @ [ ml ]))
  | _ -> None

let strip_label n = if String.length n > 1 && (n.[0] = '~' || n.[0] = '?') then String.sub n 1 (String.length n - 1) else n

(* the positions of [vi]'s borrowed parameters, by its written arrow *)
let borrowed_positions (vi : Env.value_info) =
  match Env.borrow vi with
  | [] -> []
  | bs ->
      let rec params (t : Ast.ty) = match t with TArrow (ps, _) -> ps | TRefine (_, b, _) | TSendable b -> params b | _ -> [] in
      let ps = match vi.wty with Some w -> params w | None -> [] in
      List.concat (List.mapi (fun i (n, _) -> match n with Some n when List.mem (strip_label n) (List.map strip_label bs) -> [ i ] | _ -> []) ps)

let rec arity t = match Ty.repr t with Ty.TArrow (_, _, r) -> 1 + arity r | _ -> 0

(* the instances of [sc]'s quantified variables at the occurrence type [occ] *)
let instances (sc : Ty.scheme) (occ : Ty.t) =
  let out = ref [] in
  let rec go a b =
    match (Ty.repr a, Ty.repr b) with
    | Ty.TVar { contents = Unbound (id, _) }, t when List.mem id sc.vars -> if not (List.mem_assoc id !out) then out := (id, t) :: !out
    | TCon (_, xs), TCon (_, ys) when List.compare_lengths xs ys = 0 -> List.iter2 go xs ys
    | TArrow (_, a1, r1), TArrow (_, a2, r2) -> go a1 a2; go r1 r2
    | TTuple xs, TTuple ys when List.compare_lengths xs ys = 0 -> List.iter2 go xs ys
    | TRow r1, TRow r2 ->
        let t2 = (Ty.view_row r2).tags in
        List.iter (fun (tag, p) -> match (p, List.assoc_opt tag t2) with Some p, Some (Some q) -> go p q | _ -> ()) (Ty.view_row r1).tags
    | _ -> ()
  in
  go sc.body occ;
  List.rev !out

(* R-poly at an occurrence of a top-level, sig or .nli value *)
let poly ctx (e : expr) =
  match callee_info ctx e with
  | Some vi when vi.scheme.vars <> [] ->
      let insts = instances vi.scheme e.ty in
      let names = match vi.wty with Some w -> Env.written_vars [ (w, vi.scheme.body) ] | None -> [] in
      let id_of t = match Ty.repr t with Ty.TVar { contents = Unbound (id, _) } -> Some id | _ -> None in
      let affine = List.filter_map (fun n -> Option.bind (List.assoc_opt n names) id_of) (Env.affine vi) in
      List.iter
        (fun (id, t) ->
          if (not (List.mem id affine)) && once_ty ctx t then
            let vname =
              match List.find_opt (fun (_, t) -> id_of t = Some id) names with
              | Some (n, _) -> n
              | None -> (
                  let rec idx i = function [] -> 0 | x :: r -> if x = id then i else idx (i + 1) r in
                  Ty.var_name (idx 0 vi.scheme.vars))
            in
            let callee = clip 60 (Option.value (callee_name e) ~default:"the callee") in
            let fix =
              match (vi.origin, callee_name e) with
              (* the default is dropped when the value is there *)
              | `Prelude, Some ("Option.value" | "Result.value") ->
                  Printf.sprintf "`%s` drops its once default when the value is present; match on the %s and consume each value in its arm" callee
                    (if callee = "Option.value" then "option" else "result")
              | _ -> Printf.sprintf "`%s` is instantiated here with the once type `%s`; mark the item (affine %s) if it uses it at most once" vname (ty_text t) vname
            in
            report ctx.g ~code:"once/polymorphic" (site_of e) ~fixes:[ hint fix ]
              (Printf.sprintf "`%s` is not affine in `%s`" callee vname))
        insts
  | _ -> ()

let comparisons = [ "="; "<>"; "<"; "<="; ">"; ">="; "compare" ]

(* the ids Infer's let generalisation quantified at the initialiser or letrec member body [x] *)
let gen_ids ctx (x : expr) =
  List.find_map (fun ((y : expr), ids) -> if y == x then Some ids else None) (Hashtbl.find_all ctx.g.letgen (site_of x))

(* a local generalised binding is never affine; a once instance of one of its
   variables is once/polymorphic *)
let local_poly ctx b (e : expr) =
  match b.lpoly with
  | None -> ()
  | Some (ids, t) ->
      List.iter
        (fun (id, inst) ->
          if once_ty ctx inst then
            let rec idx i = function [] -> 0 | x :: r -> if x = id then i else idx (i + 1) r in
            let v = Ty.var_name (idx 0 ids) in
            report ctx.g ~code:"once/polymorphic" (site_of e)
              ~fixes:[ hint (Printf.sprintf "lift `%s` to a top-level fn and declare (affine %s)" b.name v) ]
              (Printf.sprintf "`%s` is not affine in `%s`" b.name v))
        (instances { Ty.vars = ids; rvars = []; body = t } e.ty)

(* the number of parameters the callee declares (its written arrow, a user fn's parameters), else
   the arrows of its type (a complete call may return an arrow) *)
let rec written_arrow (t : Ast.ty) = match t with TArrow _ -> true | TRefine (_, b, _) | TSendable b -> written_arrow b | _ -> false

let declared_arity ctx (f : expr) =
  let written (vi : Env.value_info) =
    let rec params (t : Ast.ty) =
      match t with TArrow (ps, r) -> Some (List.length ps, written_arrow r) | TRefine (_, b, _) | TSendable b -> params b | _ -> None
    in
    Option.bind vi.wty params
  in
  match f.e with
  | Var { nli = Some vi; _ } -> written vi
  | Var { def = Some p; _ } -> (
      match Hashtbl.find_opt ctx.g.arities p with
      | Some n -> Some n
      | None -> Option.bind (Hashtbl.find_opt ctx.g.uvals (site_of f)) written)
  | _ -> None

(* the application [e] of [f] to [args] is partial: fewer arguments than the callee declares, or
   a result that is an arrow although the declared result is not a written arrow (a type variable
   instantiated at one); an unknown callee by the arrows of its type *)
let is_partial ctx (e : expr) (f : expr) args =
  match declared_arity ctx f with
  | Some (n, ret_arrow) -> List.length args < n || ((not ret_arrow) && arity e.ty > 0)
  | None -> List.length args < arity f.ty

(* ---------- the walk ---------- *)

let rec expr ctx (s : states) (e : expr) : states =
  match s with
  | None -> None
  | Some _ -> (
      (if ctx.anames <> [] then
         match Hashtbl.find_opt ctx.g.annots (site_of e) with
         | Some w -> (
             match written_container ctx w with
             | Some (h, n) -> in_container ctx (site_of e) h n
             | None -> Option.iter (fun (p, a) -> in_container ctx (site_of e) (Ty.path_to_string p) (Ty.to_string a)) (container ctx e.ty))
         | None -> ());
      match e.e with
      | Lit _ | Omit -> s
      | Todo _ | Unreachable -> None
      | Var _ -> (
          match local_binder ctx e with
          | Some b ->
              if tracked ctx b e then consume ctx s b e
              else (
                local_poly ctx b e;
                s)
          | None ->
              poly ctx e;
              s)
      | App (f, args) -> app ctx s e f args
      | List xs ->
          (match List.find_opt (fun (x : expr) -> once_ty ctx x.ty) xs with
          | Some x -> in_container ctx (site_of x) "list" (Ty.to_string x.ty)
          | None -> ());
          exprs ctx s xs
      | Tuple xs -> exprs ctx s xs
      | Record (fs, _) ->
          construct ctx e (List.map snd fs);
          exprs ctx s (List.map snd fs)
      | Ctor { args; row_tag; ml; _ } ->
          if not row_tag then (
            if ml = "::" then (
              match args with
              | x :: _ when once_ty ctx x.ty -> in_container ctx (site_of x) "list" (Ty.to_string x.ty)
              | _ -> ())
            else construct ctx e args);
          exprs ctx s args
      | Update (r, fs, _) ->
          construct ctx e (List.map snd fs);
          exprs ctx s (r :: List.map snd fs)
      | Field (x, _, _, _) -> (
          match tracked_binder ctx x with
          | Some b when (b.borrowed || ctx.guard || ctx.spec) && ctx.depth = b.bdepth ->
              if once_ty ctx e.ty then if ctx.guard || ctx.spec then consume ctx s b x else (escape ctx b (site_of x); s) else read ctx s b x
          | _ -> expr ctx s x)
      | Lambda (ps, body) ->
          let eta = is_eta_lambda ps in
          let callee = if eta then match body.e with App (f, _) -> callee_name f | _ -> None else None in
          let ctx1 = { ctx with depth = ctx.depth + 1; eta; guard = false; callee } in
          let ctx1, bs = bind ctx1 ~at:e.path ~dflt:(site_of e) (List.map (fun (n, t) -> (n, Some t)) ps) in
          (match close ctx1 (expr ctx1 s body) bs with None -> s | s' -> s')
      | Let (binds, body) ->
          let ctx', s, bs =
            List.fold_left
              (fun (ctx, s, bs) (p, (init : expr)) ->
                let s = expr ctx s init in
                let xs = pat_binds ctx.g (Some init.ty) p in
                as_dup ctx ~bat:(parent init.path) init.ty p (site_of init);
                let ctx, b = bind ctx ~at:(parent init.path) ~dflt:(site_of init) xs in
                (* every binder of a generalised let pattern, at its component type *)
                (match gen_ids ctx init with
                | Some ids -> List.iter2 (fun x (_, t) -> Option.iter (fun t -> x.lpoly <- Some (ids, t)) t) b xs
                | None -> ());
                (ctx, s, bs @ b))
              (ctx, s, []) binds
          in
          close ctx' (expr ctx' s body) bs
      | LetQ { binds; body; _ } ->
          let ctx', s, bs =
            List.fold_left
              (fun (ctx, s, bs) (p, (init : expr), _) ->
                let s = expr ctx s init in
                error_path ctx s (site_of init);
                let ok =
                  match Ty.repr init.ty with
                  | TCon ({ modpath = []; name = "result" }, [ a; _ ]) | TCon ({ modpath = []; name = "option" }, [ a ]) -> Some a
                  | _ -> None
                in
                let xs = pat_binds ctx.g ok p in
                let ctx, b = bind ctx ~at:(parent init.path) ~dflt:(site_of init) xs in
                (ctx, s, bs @ b))
              (ctx, s, []) binds
          in
          close ctx' (expr ctx' s body) bs
      | Letrec (ms, body) ->
          let ctx', names = bind ctx ~at:e.path ~dflt:(site_of e) (List.map (fun (n, _, _, _) -> (n, None)) ms) in
          List.iter2
            (fun x (_, ps, _, (b : expr)) -> x.lpoly <- Option.map (fun ids -> (ids, Ty.arrows (List.map snd ps) b.ty)) (gen_ids ctx b))
            names ms;
          List.iter (fun (_, ps, _, b) ->
              let c1 = { ctx' with depth = ctx.depth + 1; eta = false; guard = false } in
              let c1, bs = bind c1 ~at:b.path ~dflt:(site_of b) (List.map (fun (n, t) -> (n, Some t)) ps) in
              ignore (close c1 (expr c1 s b) bs))
            ms;
          (* the members' captures were reported; the outer binders they mention count as consumed *)
          let s = List.fold_left (fun s (_, _, _, b) -> mark_captured ctx' s b) s ms in
          expr ctx' s body
      | If (c, a, b) ->
          let s = expr ctx s c in
          join [ (site_of a, expr ctx s a); (site_of b, expr ctx s b) ]
      | Match (x, cls) -> match_ ctx s e x cls
      | Do es -> exprs ctx s es
      | Coerce (x, _) | Deref x | Unsafe (x, _) -> expr ctx s x
      | Ref x ->
          if once_ty ctx x.ty then in_container ctx (site_of x) "ref" (Ty.to_string x.ty);
          expr ctx s x
      | Set (a, b) | Div (a, b) | Rem (a, b) -> exprs ctx s [ a; b ]
      | SetField (r, _, v, _) ->
          let s = match tracked_binder ctx r with Some b -> read ctx s b r | None -> expr ctx s r in
          expr ctx s v
      | Assert (p, _) | Assume p ->
          spec ctx s p;
          s
      | RuntimeCheck (_, p, k) ->
          spec ctx s p;
          expr ctx s k
      | Parallel { pool; binds; body } ->
          let s = expr ctx s pool in
          let s = exprs ctx s (List.map snd binds) in
          let ctx', bs = bind ctx ~at:e.path ~dflt:(site_of e) (List.map (fun (n, (x : expr)) -> (n, Some x.ty)) binds) in
          close ctx' (expr ctx' s body) bs)

and exprs ctx s es = List.fold_left (expr ctx) s es

(* a specification term: walked as a borrow context, its state discarded *)
and spec ctx s p = ignore (expr { ctx with spec = true; guard = false } s p)

(* the outer binders a letrec member mentions: consumed (captured was reported) *)
and mark_captured ctx s (b : expr) =
  let acc = ref s in
  let rec go (e : expr) =
    (match tracked_binder ctx e with
    | Some x when x.bdepth <= ctx.depth -> ( match !acc with Some m -> acc := Some (IM.add x.uid (Consumed (site_of e)) m) | None -> ())
    | _ -> ());
    iter go e
  in
  go b;
  !acc

and iter go (e : expr) =
  match e.e with
  | Lit _ | Var _ | Todo _ | Unreachable | Omit | Assert _ | Assume _ -> ()
  | App (f, xs) -> go f; List.iter go xs
  | List xs | Tuple xs | Do xs -> List.iter go xs
  | Ctor { args; _ } -> List.iter go args
  | Record (fs, _) -> List.iter (fun (_, x) -> go x) fs
  | Update (r, fs, _) -> go r; List.iter (fun (_, x) -> go x) fs
  | Field (x, _, _, _) | Lambda (_, x) | Coerce (x, _) | Deref x | Ref x | Unsafe (x, _) | RuntimeCheck (_, _, x) -> go x
  | Let (bs, b) -> List.iter (fun (_, x) -> go x) bs; go b
  | LetQ { binds; body; _ } -> List.iter (fun (_, x, _) -> go x) binds; go body
  | Letrec (ms, b) -> List.iter (fun (_, _, _, x) -> go x) ms; go b
  | If (a, b, c) -> go a; go b; go c
  | Match (x, cls) -> go x; List.iter (fun (c : clause) -> Option.iter go c.guard; go c.body) cls
  | Set (a, b) | Div (a, b) | Rem (a, b) | SetField (a, _, b, _) -> go a; go b
  | Parallel { pool; binds; body } -> go pool; List.iter (fun (_, x) -> go x) binds; go body

(* R-guard: an as pattern whose sub-pattern binds a once value *)
and as_dup ctx ~bat ty p at =
  let rec go ty (p : pat) =
    match p with
    | PAs (q, n) ->
        let ty = or_pat_ty ctx.g ~at:bat n ty in
        let inner = List.map (fun (m, t) -> (m, or_pat_ty ctx.g ~at:bat m t)) (pat_binds ctx.g ty q) in
        let once_opt = function Some t -> once_ty ctx t | None -> false in
        if once_opt ty && List.exists (fun (_, t) -> once_opt t) inner then
          report ctx.g ~code:"once/as-duplicate" at ~fixes:[ hint "bind the whole or its parts, not both" ]
            (Printf.sprintf "`%s` and the once value its pattern binds would both be bound; drop the `as` or bind only the parts" (base n));
        go ty q
    | PTuple ps -> (
        match Option.map Ty.repr ty with
        | Some (Ty.TTuple ts) when List.length ts = List.length ps -> List.iter2 (fun t q -> go (Some t) q) ts ps
        | _ -> List.iter (go None) ps)
    | PCtor (c, ps, row, _, _) -> List.iter2 go (ctor_args ctx.g ty c row (List.length ps)) ps
    | POr ps -> List.iter (go ty) ps
    | PCons (a, b) -> go (elem ty) a; go ty b
    | PList ps -> List.iter (go (elem ty)) ps
    | PWild | PVar _ | PLit _ | PRecord _ -> ()
  in
  go (Some ty) p

and match_ ctx s _e x cls =
  let binds_once (cl : clause) =
    let at = parent cl.body.path in
    List.exists (fun (n, t) -> match or_pat_ty ctx.g ~at n t with Some t -> once_ty ctx t | None -> false) (pat_binds ctx.g (Some x.ty) cl.pat)
  in
  (* the parts of a borrowed scrutinee are borrowed too (their escape was reported) *)
  let lent = match tracked_binder ctx x with Some b -> b.borrowed && ctx.depth = b.bdepth | None -> false in
  let s =
    match tracked_binder ctx x with
    | Some b when b.borrowed && ctx.depth = b.bdepth ->
        if List.exists binds_once cls then escape ctx b (site_of x);
        s
    | Some b when (ctx.guard || ctx.spec) && ctx.depth = b.bdepth -> if List.exists binds_once cls then consume ctx s b x else read ctx s b x
    | _ -> expr ctx s x
  in
  join
    (List.map
       (fun (cl : clause) ->
         let at = parent cl.body.path in
         as_dup ctx ~bat:at x.ty cl.pat (site_of cl.body);
         let xs = pat_binds ctx.g (Some x.ty) cl.pat in
         let ctx', bs = bind ctx ~borrows:(if lent then List.map (fun (n, _) -> base n) xs else []) ~at ~dflt:(site_of cl.body) xs in
         let s = match cl.guard with Some g -> ignore (expr { ctx' with guard = true } s g); s | None -> s in
         (site_of cl.body, close ctx' (expr ctx' s cl.body) bs))
       cls)

and app ctx s e f args =
  let prelude =
    match f.e with
    | Var { nli = Some ({ origin = `Prelude; _ } as vi); path; ml; _ } -> ( match nli_path vi path ml with [ n ] -> Some n | _ -> None)
    | _ -> None
  in
  let once_arg = List.find_opt (fun (a : expr) -> once_ty ctx a.ty) args in
  match (prelude, once_arg) with
  | Some op, Some a when List.mem op comparisons ->
      report ctx.g ~code:"once/compared" (site_of e) ~fixes:[ hint "compare through a borrowed observer, a fn with (borrow ..)" ]
        (Printf.sprintf "`%s` compares the once type `%s`; write a borrowed observer instead" op (ty_text a.ty));
      exprs ctx s args
  | Some "::", Some a when a == List.hd args ->
      in_container ctx (site_of a) "list" (Ty.to_string a.ty);
      exprs ctx s args
  | Some "ref", Some a ->
      in_container ctx (site_of a) "ref" (Ty.to_string a.ty);
      exprs ctx s args
  | _ ->
      let s = expr ctx s f in
      let borrowed = match callee_info ctx f with Some vi -> borrowed_positions vi | None -> [] in
      let partial = is_partial ctx e f args in
      (if partial then
         let callee = match callee_name f with Some c -> " of `" ^ clip 40 c ^ "`" | None -> "" in
         List.iter
           (fun (a : expr) ->
             let b = local_binder ctx a in
             let what = Option.map (fun b -> "`" ^ b.name ^ "`") b in
             let secondary = match b with Some b -> [ (fst b.bsite, snd b.bsite, "bound here") ] | None -> [] in
             if once_ty ctx a.ty then
               report ctx.g ~code:"once/partial" (site_of a) ~secondary ~fixes:[ hint "apply every argument at once" ]
                 (Printf.sprintf "%s is held by a partial application%s, which can run many times"
                    (Option.value what ~default:("a once `" ^ ty_text a.ty ^ "`")) callee))
           args);
      (* consuming arguments first, then the borrowed reads against what they left *)
      let s = List.fold_left (fun s (i, a) -> if List.mem i borrowed then s else expr ctx s a) s (List.mapi (fun i a -> (i, a)) args) in
      List.fold_left
        (fun s (i, (a : expr)) ->
          if not (List.mem i borrowed) then s
          else
            match local_binder ctx a with
            | Some b -> if tracked ctx b a then read ctx s b a else s
            | None ->
                let s = expr ctx s a in
                if once_ty ctx a.ty && s <> None && not ctx.spec then
                  report ctx.g ~code:"once/dropped" (site_of a) ~fixes:[ hint "bind it with let, pass the binder, and consume it after the call" ]
                    (Printf.sprintf "a once `%s` is borrowed by `%s` and then dropped; bind it and consume it after the call" (ty_text a.ty)
                       (clip 40 (Option.value (callee_name f) ~default:"the callee")));
                s)
        s (List.mapi (fun i a -> (i, a)) args)

(* ---------- items ---------- *)

let fresh_ctx ?(anames = []) g affine = { g; scope = []; depth = 0; eta = false; guard = false; spec = false; affine; anames; callee = None }

let fn_ g (f : fn) =
  let names = List.concat_map (function Ast.Affine ns -> ns | _ -> []) f.attrs in
  let borrows = List.concat_map (function Ast.Borrow ns -> List.map strip_label ns | _ -> []) f.attrs in
  let cells =
    if names = [] then []
    else
      let pairs = (if List.compare_lengths f.rparams f.params = 0 then List.combine f.rparams (List.map snd f.params) else []) @ [ (f.rret, f.ret) ] in
      let wv = Env.written_vars pairs in
      List.filter_map (fun n -> match Option.map Ty.repr (List.assoc_opt n wv) with Some (Ty.TVar r) -> Some r | _ -> None) names
  in
  let ctx = fresh_ctx ~anames:names g cells in
  let at = parent f.body.path in
  let ctx, bs = bind ctx ~borrows ~at ~dflt:(site_of f.body) (List.map (fun (n, t) -> (n, Some t)) f.params) in
  ignore (close ctx (expr ctx (Some IM.empty) f.body) bs);
  (* requires / ensures: specification terms over the parameters (and the result) *)
  List.iter
    (fun (label, (p : expr)) ->
      let ctx, _ = if label = "ensures" then bind ctx ~at:[ -1 ] ~dflt:(site_of p) [ ("result", Some f.ret) ] else (ctx, []) in
      spec ctx (Some IM.empty) p)
    f.contracts

(* a logic item (measure, pred, qualifier, invariant): one specification term over its parameters *)
let logic g params (b : expr) =
  let ctx, _ = bind (fresh_ctx g []) ~at:(parent b.path) ~dflt:(site_of b) (List.map (fun (n, t) -> (n, Some t)) params) in
  spec ctx (Some IM.empty) b

let body g (e : expr) = ignore (expr (fresh_ctx g []) (Some IM.empty) e)

let rec tops g (f : file) (ts : top list) =
  List.iter
    (function
      | TFn fs -> List.iter (fn_ g) fs
      | TVal { name; ty; body = b; _ } ->
          let ctx = fresh_ctx g [] in
          if once_ty ctx ty then (
            let at =
              match List.find_opt (fun (d : lint_decl) -> d.lkind = "val" && List.rev d.lname <> [] && List.hd (List.rev d.lname) = name) f.lint_decls with
              | Some d -> (d.lloc, d.lpath)
              | None -> site_of b
            in
            report g ~code:"once/toplevel" at ~fixes:[ hint "make it a fn that returns a fresh value" ]
              (Printf.sprintf "top-level `%s` has the once type `%s`; a global can be read many times" name (ty_text ty)));
          body g b
      | TTest (_, e) | TTestIo (_, e) -> body g e
      | TProperty { binds; body = b; _ } ->
          let ctx = fresh_ctx g [] in
          let s = exprs ctx (Some IM.empty) (List.map snd binds) in
          let ctx, bs = bind ctx ~at:b.path ~dflt:(site_of b) (List.map (fun (n, _) -> (n, None)) binds) in
          ignore (close ctx (expr ctx s b) bs)
      | TModule { body = b; _ } | TFunctor { body = b; _ } -> tops g f b
      | TMeasure m -> logic g m.params m.body
      | TPred { params; body = b; _ } | TQualifier { params; body = b; _ } | TInvariant { params; body = b; _ } -> logic g params b
      | TType _ | TModuleApp _ | TSig _ | TOpen _ -> ())
    ts

(* ---------- shared once values: sig and .nli vals ---------- *)

let shared_diag g ~at name ty =
  report g ~code:"once/toplevel" at ~fixes:[ hint (Printf.sprintf "declare `%s` as a factory (-> unit %s)" (clip 40 name) (clip 60 ty)) ]
    (Printf.sprintf "`%s` has once type `%s`; a shared value is unbounded uses \xe2\x80\x94 export a factory `(-> unit %s)` instead" (clip 30 name)
       (clip 30 ty) (clip 30 ty))

(* a signature's vals of once type; its own [(type t once)] items are once in its scope *)
let sig_vals g (items : sig_item list) =
  let own = List.filter_map (function SigType (n, _, _, (a : Ast.tyattrs), _) when a.sonce -> Some n | _ -> None) items in
  let decl (p : Ty.path) = g.decl p || (p.modpath = [] && List.mem p.name own) in
  List.iter
    (function
      | SigVal (n, sc, w) when Ty.once ~decl ~affine:(fun _ -> false) sc.body -> shared_diag g ~at:w.wsite n (Ty.to_string sc.body)
      | _ -> ())
    items

let rec shared_tops g (ts : top list) =
  List.iter
    (function
      | TModule { sg; body; _ } -> Option.iter (sig_vals g) sg; shared_tops g body
      | TFunctor { params; sg; body; _ } ->
          List.iter (fun (_, _, items) -> sig_vals g items) params;
          Option.iter (sig_vals g) sg;
          shared_tops g body
      | TSig { items; _ } -> sig_vals g items
      | _ -> ())
    ts

let shared g (f : file) =
  Option.iter (sig_vals g) f.file_sig;
  shared_tops g f.tops;
  List.iter
    (fun (i : import) ->
      let im = String.split_on_char '.' i.imodule in
      let is_once mods n = List.exists (fun (p : Ty.path) -> p.name = n && p.modpath = im @ mods) g.once_paths in
      List.iter
        (function
          | Nli.NVal { name; ty; span; path; _ } when Nli.written_once ~is_once ty -> shared_diag g ~at:(span, path) name (Ast.ty_text ty)
          | _ -> ())
        i.iitems)
    f.imports

(* each user fn's declared parameter count by its value path (module path @ name) *)
let rec arities g pre (ts : top list) =
  List.iter
    (function
      | TFn fs -> List.iter (fun (fn : fn) -> Hashtbl.replace g.arities (pre @ [ fn.name ]) (List.length fn.params, written_arrow fn.rret)) fs
      | TModule { name; body; _ } | TFunctor { name; body; _ } -> arities g (pre @ [ name ]) body
      | _ -> ())
    ts

(* ---------- the gate ---------- *)

let rec has_affine (ts : top list) =
  List.exists
    (function
      | TFn fs -> List.exists (fun (f : fn) -> List.exists (function Ast.Affine _ -> true | _ -> false) f.attrs) fs
      | TModule { body; _ } | TFunctor { body; _ } -> has_affine body
      | _ -> false)
    ts

let decl_of (f : file) =
  let pre = Env.prelude_once () in
  fun p -> List.mem p f.once_types || List.mem p pre

let rec ty_mentions ps t =
  match Ty.repr t with
  | Ty.TCon (p, args) -> List.mem p ps || List.exists (ty_mentions ps) args
  | TTuple ts -> List.exists (ty_mentions ps) ts
  | TArrow (_, a, b) -> ty_mentions ps a || ty_mentions ps b
  | TRow r -> List.exists (fun (_, p) -> match p with Some p -> ty_mentions ps p | None -> false) (Ty.view_row r).tags
  | TVar _ -> false

exception Mentioned

(* a prelude once type ([Sql.conn]) reaches a file through a written type (a type
   declaration, a fn's parameters or result, a val's type, a lambda parameter) or through a prelude
   or imported value whose instance holds it ([Sql.connect], [Sql.with-conn]); the file declares
   none of them, so [once_types] is empty. The declarations are scanned first; the expression walk
   only looks at [Var]s of .nli values and lambda parameters, and stops at the first hit. *)
let mentions_prelude_once (f : file) =
  match Env.prelude_once () with
  | [] -> false
  | ps -> (
      let ty t = if ty_mentions ps t then raise Mentioned in
      let visit (e : expr) =
        match e.e with
        | Var { nli = Some _; _ } -> ty e.ty
        | Lambda (params, _) -> List.iter (fun (_, t) -> ty t) params
        | _ -> ()
      in
      let def (d : typedef) =
        match d.ddef with
        | `Variant cs -> List.iter (fun (_, ts) -> List.iter ty ts) cs
        | `Record fs -> List.iter (fun (_, t, _) -> ty t) fs
        | `Alias t -> ty t
        | `Gadt cs -> List.iter (fun (_, _, ts, r) -> List.iter ty ts; ty r) cs
        | `Abstract -> ()
      in
      let rec tops ts =
        List.iter
          (function
            | TFn fs ->
                List.iter (fun (fn : fn) -> List.iter (fun (_, t) -> ty t) fn.params; ty fn.ret) fs;
                List.iter (fun (fn : fn) -> Infer.iter_expr visit fn.body) fs
            | TVal { ty = t; body; _ } -> ty t; Infer.iter_expr visit body
            | TTest (_, b) | TTestIo (_, b) -> Infer.iter_expr visit b
            | TProperty p -> List.iter (fun (_, b) -> Infer.iter_expr visit b) p.binds; Infer.iter_expr visit p.body
            | TModule { body; _ } | TFunctor { body; _ } -> tops body
            | _ -> ())
          ts
      in
      try
        List.iter def f.typedefs;
        tops f.tops;
        false
      with Mentioned -> true)

(* The file's own, imported and functor-parameter once types, and (affine ..) fns, read off the
   declarations; then a prelude once type the file uses *)
let mentions (f : file) = f.once_types <> [] || has_affine f.tops || mentions_prelude_once f

let check_file ~src:(_ : Sexp.top list) (f : file) : Diag.t list =
  let g =
    {
      decl = decl_of f;
      uvals = Hashtbl.create 64;
      typedefs = Hashtbl.create 16;
      ptypes = Hashtbl.create 64;
      fbinders = Hashtbl.create 64;
      letgen = Hashtbl.create 16;
      arities = Hashtbl.create 32;
      annots = Hashtbl.create 16;
      once_paths = f.once_types @ Env.prelude_once ();
      out = [];
      seen = Hashtbl.create 16;
    }
  in
  List.iter (fun (n, l, p) -> match p with top :: _ -> Hashtbl.add g.fbinders (n, top) (l, p) | [] -> ()) f.binders;
  List.iter (fun (n, l, p, t) -> if not (Hashtbl.mem g.ptypes (n, (l, p))) then Hashtbl.add g.ptypes (n, (l, p)) t) f.pat_types;
  List.iter (fun ((x : expr), ids) -> Hashtbl.add g.letgen (site_of x) (x, ids)) f.let_gen;
  arities g [] f.tops;
  List.iter (fun (k, v) -> Hashtbl.replace g.uvals k v) f.uvals;
  List.iter (fun (td : typedef) -> Hashtbl.replace g.typedefs td.dpath td) f.typedefs;
  List.iter (fun (k, w) -> Hashtbl.replace g.annots k w) f.annots;
  tops g f f.tops;
  shared g f;
  Diag.sort g.out
