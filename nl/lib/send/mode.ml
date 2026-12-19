(* Capture analysis, group modes and moded types of expressions (spec 07 §5.1, §8, §9). See mode.mli. *)

open Tast

type witness = Free of string * string | Via of string list
type tmode = { mode : Mty.mode; witness : witness option }
type site = Loc.span * int list

(* why a top arrow is Local: the witness and where it is mentioned *)
type wit = (witness * site) option

type kind =
  | KParam of Mty.t  (* a top-level fn parameter: its written Mty *)
  | KPlain  (* plain of the occurrence type *)
  | KBound of (Mty.t * wit) Lazy.t  (* a let-bound PVar, a parallel name, a written payload *)
  | KScheme of (Mty.t * wit) Lazy.t
      (* a let alias of a value with a kept scheme (top-level, .nli, or another such alias): the
         uninstantiated scheme, (sendable a) flags intact, instantiated at each occurrence *)
  | KAssumed of Mty.t Lazy.t  (* bound directly to (unsafe_sendable e _): grade Sendable *)
  | KRec of rcell  (* a letrec member *)
  | KProj of Mty.t option Lazy.t  (* a pattern binder: its projection of the scrutinee's Mty, or plain *)

and rcell = { mutable rmode : Mty.mode; mutable rwit : wit; rparams : Ty.t list; rret : Ty.t }

type binder = { bml : string; bsite : site option; kind : kind; uid : int; bty : Ty.t option }
type scope = { binders : binder list; sinside : string list; srigid : int list; sgen : int list; sflag : int list }
(* sgen: the variables of the enclosing generalised let or letrec bindings (a subset of srigid);
   sflag: the locally abstract constants the enclosing GADT-matching fn writes (sendable a) (ids) *)

let inside sc = sc.sinside
let rigid sc = sc.srigid
let flagged sc = sc.sflag
let let_rigid sc = sc.sgen

type capture = { name : string; ty : string; first : site; binder : site option; grade : Grade.grade }

type topdef =
  | DFn of { fn : fn; finside : string list; members : (string list * fn) list }
  | DVal of { vname : string; vty : Ty.t; rty : Ast.ty; vbody : expr; vinside : string list; vsite : site }

type topinfo = { mutable tm : Mty.mode; mutable twit : wit; mutable state : [ `Todo | `Busy | `Done ] }

type ctx = {
  genv : Grade.env;
  variance : Ty.path -> Variance.variance list;
  tydefs : Tydefs.t;
  written : (Ty.path, Ast.tydecl) Hashtbl.t;  (* the file's type declarations as written *)
  defs : (string list, topdef) Hashtbl.t;
  info : (string list, topinfo) Hashtbl.t;
  sealed : (string list, string list * Mty.t Lazy.t) Hashtbl.t;
      (* def path -> sealing module, declared Mty (the signature's types requalified to the module's paths) *)
  params : (string list, Mty.t Lazy.t) Hashtbl.t;
      (* a functor parameter's sig val by def path (functor @ [X; n]) -> its declared Mty, the
         signature's types at the parameter's ["$param"; F; X] paths: what the body sees (07 §2.3, §5) *)
  import_names : (string, string list) Hashtbl.t;  (* an imported val's ml name -> its qualified nl path *)
  fbinders : (string * Loc.span * int list) list;
  conf : (site * Mty.failure * string) list ref;  (* reversed *)
  conf_seen : (Loc.span * int list * int list * string, unit) Hashtbl.t;
  let_gen : (Loc.span * int list, (expr * int list) list) Hashtbl.t;
      (* Tast.file.let_gen by span and path, each entry decided by the node itself (physical identity) *)
  expand : string list -> Mty.expand;  (* the file's written aliases seen from a module path (Mty.expander) *)
  annots : (Loc.span * int list, Ast.ty) Hashtbl.t;  (* Tast.file.annots *)
}

let counter = ref 0

let fresh () =
  incr counter;
  !counter

let rec is_prefix pre l = match (pre, l) with [], _ -> true | x :: p, y :: l -> x = y && is_prefix p l | _ -> false
let parent p = match List.rev p with _ :: r -> List.rev r | [] -> []
let jmode a b = if a = Mty.Local || b = Mty.Local then Mty.Local else Mty.Sendable
let top_of = function Mty.Arrow (m, _, _) -> Some m | _ -> None
let set_top m = function Mty.Arrow (_, ps, r) -> Mty.Arrow (m, ps, r) | t -> t
let site_of (e : expr) : site = (e.loc, e.path)

(* A local's nl name. Tast spells a marked local [name__n] (Infer.local_ml), which a user name such as
   [x__1] cannot be told from by spelling alone; the binder atom tells them apart: a marked
   binder's atom is the template's [name], a user's is the whole [x__1]. So the suffix is dropped
   only when the binder site is known and its width is the base name's. *)
let display_local ml (site : site option) =
  match (Mlname.split_mark ml, site) with
  | (base, mark), Some (l, _) when mark <> "" && l.Loc.stop.off - l.start.off = String.length base -> base
  | _ -> ml

(* ---------- .nli names ---------- *)

let names_of ~modpath (items : Nli.item list) tbl =
  List.iter
    (function
      | Nli.NVal { name; attrs; _ } ->
          let pre, n = Env.split_dotted name in
          Hashtbl.add tbl (Env.nli_ml_name ~modpath name attrs) (modpath @ pre @ [ n ])
      | NType _ -> ())
    items

let prelude_names =
  lazy
    (let t = Hashtbl.create 256 in
     List.iter
       (fun (mname, src) ->
         match Nli.parse ~prelude:true ~file:(mname ^ ".nli") src with
         | Ok items -> names_of ~modpath:(if mname = "" then [] else [ mname ]) items t
         | Error _ -> ())
       Nli.prelude_files;
     t)

(* The qualified nl path of an .nli val occurrence: the candidate whose module path ends with the
   path as written (an [open] shortens it), else the first, else the path as written. *)
let nli_path tbl (v_path : string list) ml =
  let ends_with suf l =
    let n = List.length l and k = List.length suf in
    k <= n && List.filteri (fun i _ -> i >= n - k) l = suf
  in
  match Hashtbl.find_all tbl ml with
  | [] -> v_path @ [ ml ]
  | cands -> (
      match List.find_opt (fun p -> ends_with v_path (parent p)) cands with Some p -> p | None -> List.hd (List.rev cands))

(* ---------- binder sites ---------- *)

(* The [nth] binder atom spelled [name] under [at] and outside every [exclude] subtree. *)
let find_site ctx ?(nth = 0) ~at ~exclude name : site option =
  let cands =
    List.filter
      (fun (n, _, p) -> n = name && is_prefix at p && not (List.exists (fun x -> is_prefix x p) exclude))
      ctx.fbinders
  in
  match (List.nth_opt cands nth, cands) with
  | Some (_, l, p), _ | None, (_, l, p) :: _ -> Some (l, p)
  | None, [] -> None

(* The types of a pattern's binders where the pattern's shape gives them (a variable, an alias, a
   tuple); the others are unknown ([locals] leaves them out). *)
let rec pat_tys (ty : Ty.t) (p : pat) : (string * Ty.t) list =
  match (p, Ty.repr ty) with
  | PVar n, _ -> [ (n, ty) ]
  | PAs (q, n), _ -> pat_tys ty q @ [ (n, ty) ]
  | PTuple ps, TTuple ts when List.length ps = List.length ts -> List.concat (List.map2 pat_tys ts ps)
  | _ -> []

let mk ?ty name site kind = { bml = name; bsite = site; kind; uid = fresh (); bty = ty }
let push sc bs = { sc with binders = List.rev_append bs sc.binders }
let lookup sc ml = List.find_opt (fun b -> b.bml = ml) sc.binders

(* the scope of a generalised let initialiser or letrec member body: its binding's generalised
   variables are rigid there, as a top-level fn's scheme variables are in its body *)
let gen_scope ctx sc (x : expr) =
  match Option.bind (Hashtbl.find_opt ctx.let_gen (x.loc, x.path)) (List.find_opt (fun (y, _) -> y == x)) with
  | Some (_, ids) -> { sc with srigid = List.sort_uniq compare (ids @ sc.srigid); sgen = List.sort_uniq compare (ids @ sc.sgen) }
  | None -> sc

(* ---------- written declarations ---------- *)

(* A user type's declaration, for its parameters and the written Mty of a constructor's arguments or of a
   field. A locally abstract constant prints by its bare name and is never a user type of that name. *)
let decl_of ctx (p : Ty.path) = if Ty.is_abstract p then None else Tydefs.find ctx.tydefs (Ty.path_to_string p)

let ow ctx ~inside w t = Mty.of_written ~expand:(ctx.expand inside) w t
let rec is_sendable_ty : Ast.ty -> bool = function Ast.TSendable _ -> true | TRefine (_, w, _) -> is_sendable_ty w | _ -> false
let zip ctx ~inside wt t = match wt with Some w -> ow ctx ~inside w t | None -> Mty.plain t

let ctor_args ctx (p : Ty.path) c : (int list * Mty.t list) option =
  match decl_of ctx p with
  | Some { ddef = `Variant cs; dparams; _ } -> (
      match List.assoc_opt c cs with
      | None -> None
      | Some ts ->
          let ws =
            match Option.map (fun (d : Ast.tydecl) -> d.tdef) (Hashtbl.find_opt ctx.written p) with
            | Some (Ast.Variant (wcs, _)) -> List.assoc_opt c wcs
            | _ -> None
          in
          let ms =
            match ws with
            | Some ws when List.length ws = List.length ts -> List.map2 (fun w t -> zip ctx ~inside:p.modpath (Some w) t) ws ts
            | _ -> List.map Mty.plain ts
          in
          Some (dparams, ms))
  | Some { ddef = `Gadt cs; dparams; _ } -> (
      (* a GADT constructor: its written argument types over its own variables; the "parameters"
         are, per head position, the variable its result index is (a fresh id where the index is
         not a bare variable: indices are not values), so an instance binds each variable to the
         argument at its position *)
      match List.find_opt (fun (c', _, _, _) -> c' = c) cs with
      | None -> None
      | Some (_, vars, ts, result) ->
          let ws =
            match Option.map (fun (d : Ast.tydecl) -> d.tdef) (Hashtbl.find_opt ctx.written p) with
            | Some (Ast.Gadt gs) ->
                Option.map (fun (g : Ast.gctor) -> List.map snd g.gargs) (List.find_opt (fun (g : Ast.gctor) -> g.gname.name = c) gs)
            | _ -> None
          in
          let ms =
            match ws with
            | Some ws when List.length ws = List.length ts -> List.map2 (fun w t -> zip ctx ~inside:p.modpath (Some w) t) ws ts
            | _ -> List.map Mty.plain ts
          in
          let dps =
            match Ty.repr result with
            | TCon (_, ixs) when List.length ixs = List.length dparams ->
                List.map (fun ix -> match Ty.repr ix with TVar { contents = Unbound (id, _) } -> id | _ -> Ty.fresh_id ()) ixs
            | _ -> List.map (fun _ -> Ty.fresh_id ()) dparams
          in
          (* a variable no position binds as a bare index (it occurs only inside indices) is the
             local sentinel: its instance is not recovered from the type's arguments *)
          let unbound =
            List.filter_map (fun (n, id) -> if List.mem id dps then None else Some (id, Mty.index_var n)) vars
          in
          Some (dps, List.map (Mty.subst unbound) ms))
  | _ -> None

let field_of ctx (p : Ty.path) f : (int list * Mty.t) option =
  match decl_of ctx p with
  | Some { ddef = `Record fs; dparams; _ } -> (
      match List.find_opt (fun (n, _, _) -> n = f) fs with
      | None -> None
      | Some (_, t, _) ->
          let w =
            match Option.map (fun (d : Ast.tydecl) -> d.tdef) (Hashtbl.find_opt ctx.written p) with
            | Some (Ast.Record wfs) ->
                Option.map (fun (x : Ast.field) -> x.fty) (List.find_opt (fun (x : Ast.field) -> x.fname.name = f) wfs)
            | _ -> None
          in
          Some (dparams, zip ctx ~inside:p.modpath w t))
  | _ -> None

let row_path : Ty.path = { modpath = []; name = "$row" }

(* [Con (p, args)] for a literal of type [ty]: each parameter from the bindings [bs] (already
   joined per variable, [join_binds]), except where the instance argument is an error row, else the
   instance argument. *)
let structural (ty : Ty.t) dparams bs =
  match Mty.plain ty with
  | Mty.Con (p, inst) when List.length inst = List.length dparams ->
      Mty.Con
        ( p,
          List.map2
            (fun id i ->
              match (i, List.assoc_opt id bs) with
              | Mty.Con (q, _), _ when q = row_path -> i
              | _, Some m -> m
              | _, None -> i)
            dparams inst )
  | m -> m

let rec take n l = if n = 0 then [] else match l with [] -> [] | x :: l -> x :: take (n - 1) l
let rec drop n l = if n = 0 then l else match l with [] -> [] | _ :: l -> drop (n - 1) l

(* ---------- the walk ---------- *)

let record_conflict ctx (x : expr) (f : Mty.failure) msg =
  let k = (x.loc, x.path, f.at, msg) in
  if not (Hashtbl.mem ctx.conf_seen k) then (
    Hashtbl.replace ctx.conf_seen k ();
    ctx.conf := ((x.loc, x.path), f, msg) :: !(ctx.conf))

(* One binding per variable: every binding [Mty.bind] found for it, from every argument, payload or
   field, joined (07 §5.1: the instance must cover each of them). A variable whose bindings have no
   join (an invariant argument or an arity they disagree on) is a conflict, recorded at
   [at] with the variable's name ([name id]); it is dropped from the bindings, so the result falls
   back to the instance type ([plain]), which [Send] reports as [send/mode-mismatch]. *)
let join_binds ctx ~(at : expr) ~(name : int -> string) (bs : (int * Mty.t) list) : (int * Mty.t) list =
  let order = List.fold_left (fun acc (i, _) -> if List.mem i acc then acc else acc @ [ i ]) [] bs in
  List.filter_map
    (fun id ->
      match List.filter_map (fun (i, m) -> if i = id then Some m else None) bs with
      | [] -> None
      | m :: ms -> (
          let r = List.fold_left (fun acc m -> Result.bind acc (fun a -> Mty.join ~variance:ctx.variance a m)) (Ok m) ms in
          match r with
          | Ok j -> Some (id, j)
          | Error f ->
              record_conflict ctx at f ("the arguments instantiate `" ^ name id ^ "` with incompatible modes");
              None))
    order

(* the 02 §3.2 name [Mty.to_string] gives variable [id] of [m]: a, b, .. by first appearance *)
let var_name m id =
  let rec ids acc = function
    | Mty.Var (i, _) -> if List.mem i acc then acc else acc @ [ i ]
    | Arrow (_, ps, r) -> ids (List.fold_left ids acc ps) r
    | Con (_, ts) | Tuple ts -> List.fold_left ids acc ts
  in
  let rec idx i = function [] -> None | x :: r -> if x = id then Some i else idx (i + 1) r in
  match idx 0 (ids [] m) with
  | Some i when i < 26 -> String.make 1 (Char.chr (Char.code 'a' + i))
  | Some i -> "a" ^ string_of_int i
  | None -> "_"

(* a type parameter's name by its position among the declaration's parameters *)
let param_name dparams id =
  let rec idx i = function [] -> "_" | x :: r -> if x = id then String.make 1 (Char.chr (Char.code 'a' + (i mod 26))) else idx (i + 1) r in
  idx 0 dparams

let sig_type_names items = List.filter_map (function SigType (n, _, _, _, _) -> Some n | _ -> None) items

(* a functor parameter's types: Modules' [["$param"; F; X]] (as Grade's fixed declarations) *)
let param_path m x = [ "$param"; String.concat "." m; x ]

(* an occurrence type's locally abstract constants instantiate a scheme as the annotation variables
   they stand for, so a parameter written (sendable a) keeps its flag at its occurrences *)
let inst m (ty : Ty.t) = Mty.subst_keep (Mty.bind m (Mty.unabstract (Mty.plain ty))) m

let fn_mty ctx ~inside (f : fn) mode =
  let tys = List.map snd f.params in
  (* the arrow with its labels and an optional's payload, as [rparams] writes it *)
  let arrow = Tast.fn_arrow f in
  let m =
    if List.length f.rparams = List.length tys && tys <> [] then
      ow ctx ~inside (Ast.TArrow (List.map (fun w -> (None, w)) f.rparams, f.rret)) arrow
    else match tys with [] -> ow ctx ~inside f.rret f.ret | _ -> Mty.plain arrow
  in
  let m = if f.abstracts = [] then m else Mty.unabstract m in
  set_top mode m

let rec var_ids acc = function
  | Mty.Var (id, fl) -> (id, fl) :: acc
  | Arrow (_, ps, r) -> var_ids (List.fold_left var_ids acc ps) r
  | Con (_, ts) | Tuple ts -> List.fold_left var_ids acc ts

(* the variables of a top-level fn's or val's written type without (sendable a): G-Var local in
   its body *)
let rigid_of m =
  let ids = var_ids [] m in
  List.sort_uniq compare (List.filter_map (fun (id, fl) -> if fl || List.mem (id, true) ids then None else Some id) ids)

let val_scope ctx inside (ty : Ty.t) (rty : Ast.ty) = { binders = []; sinside = inside; srigid = rigid_of (ow ctx ~inside rty ty); sgen = []; sflag = [] }

let fn_scope ctx inside (f : fn) =
  let m = fn_mty ctx ~inside f Mty.Sendable in
  let rigid = rigid_of m in
  let ps = match m with Mty.Arrow (_, ps, _) when List.length ps = List.length f.params -> ps | _ -> List.map (fun (_, t) -> Mty.plain t) f.params in
  let at = parent f.body.path and exclude = f.body.path :: List.map (fun (_, (c : expr)) -> c.path) f.contracts in
  let bs = List.map2 (fun (n, t) pm -> mk ~ty:t n (find_site ctx ~at ~exclude n) (KParam pm)) f.params ps in
  (* a GADT-matching fn: its (sendable a) constants are sendable wherever the body meets them *)
  let sflag = if f.abstracts = [] then [] else List.sort_uniq compare (List.filter_map (fun (id, fl) -> if fl then Some id else None) (var_ids [] m)) in
  push { binders = []; sinside = inside; srigid = rigid; sgen = []; sflag } bs

(* what a [Var] denotes *)
type denot = Local of binder | Top of string list | Nli of Env.value_info | Unknown

(* by binder (lexical, innermost first) for a local, by def path for a top-level user value, by
   its .nli entry for a prelude or imported value *)
let denot_of sc (e : expr) =
  match e.e with
  | Var { ml; def = None; nli = None; _ } -> ( match lookup sc ml with Some b -> Local b | None -> Unknown)
  | Var { def = Some p; _ } -> Top p
  | Var { nli = Some vi; _ } -> Nli vi
  | _ -> Unknown

let rec info ctx p : topinfo option =
  match (Hashtbl.find_opt ctx.info p, Hashtbl.find_opt ctx.defs p) with
  | Some i, _ when i.state <> `Todo -> Some i
  | Some i, Some (DFn { members; finside; _ }) ->
      let cells = List.map (fun (q, f) -> (Hashtbl.find ctx.info q, f)) members in
      List.iter (fun (c, _) -> c.tm <- Mty.Sendable; c.twit <- None; c.state <- `Busy) cells;
      let rec loop () =
        let changed =
          List.fold_left
            (fun ch (c, (f : fn)) ->
              let start = !counter in
              let sc = fn_scope ctx finside f in
              let m, w = mode_of_caps (free_vars ctx ~start sc f.body) in
              let ch = ch || m <> c.tm in
              c.tm <- m;
              c.twit <- w;
              ch)
            false cells
        in
        if changed then loop ()
      in
      loop ();
      List.iter (fun (c, _) -> c.state <- `Done) cells;
      Some i
  | Some i, Some (DVal { vty; rty; vbody; vinside; _ }) ->
      i.state <- `Busy;
      let written = ow ctx ~inside:vinside rty vty in
      (match written with
      | Mty.Arrow (Local, _, _) ->
          let m, w = mtyw ctx (val_scope ctx vinside vty rty) vbody in
          let md = Option.value (top_of m) ~default:Mty.Local in
          i.tm <- md;
          i.twit <- (if md = Local then w else None)
      | Mty.Arrow (m, _, _) -> i.tm <- m
      | _ -> (
          match Grade.of_mty ctx.genv ~inside:vinside ~rigid:[] written with
          | Sendable -> i.tm <- Sendable
          | Local _ -> i.tm <- Local));
      i.state <- `Done;
      Some i
  | _ -> None

(* The Mty of a [Var] before instantiation, and the witness of a Local top arrow. *)
and var_scheme ctx sc (e : expr) : Mty.t * wit =
  match e.e with
  | Var { ml; path; _ } -> (
      match denot_of sc e with
      | Local b -> (
          match b.kind with
          | KParam m -> (m, None)
          | KPlain -> (Mty.plain e.ty, None)
          | KBound l | KScheme l -> Lazy.force l
          | KProj l -> ( match Lazy.force l with Some m -> (m, None) | None -> (Mty.plain e.ty, None))
          | KAssumed l -> (Lazy.force l, None)
          | KRec r -> (
              match r.rparams with
              | [] -> (Mty.plain e.ty, None)
              | ps -> (Mty.Arrow (r.rmode, List.map Mty.plain ps, Mty.plain r.rret), r.rwit)))
      | Top p -> (
          match Hashtbl.find_opt ctx.sealed p with
          | Some (m, d) when not (is_prefix m sc.sinside) -> (Lazy.force d, None)
          | _ when Hashtbl.mem ctx.params p -> (Lazy.force (Hashtbl.find ctx.params p), None)
          | _ -> (
              let via md = if md = Mty.Local then Some (Via p, site_of e) else None in
              match (Hashtbl.find_opt ctx.defs p, info ctx p) with
              | Some (DFn { fn; _ }), Some i -> (fn_mty ctx ~inside:(parent p) fn i.tm, via i.tm)
              | Some (DVal { vty; rty; _ }), Some i -> (
                  match ow ctx ~inside:(parent p) rty vty with
                  | Mty.Arrow (_, ps, r) -> (Mty.Arrow (i.tm, ps, r), via i.tm)
                  | m -> (m, None))
              | _ -> (Mty.plain e.ty, None)))
      | Nli vi ->
          let w = match vi.wty with Some w -> Mty.of_written w vi.scheme.body | None -> Mty.plain vi.scheme.body in
          let md, full =
            match vi.origin with
            | `Prelude ->
                let full = nli_path (Lazy.force prelude_names) path ml in
                let eio = (match path with "Eio" :: _ -> true | _ -> false) || match full with "Eio" :: _ -> true | _ -> false in
                ((if eio || List.mem Nli.Effect_ambient vi.attrs then Mty.Local else Sendable), full)
            | `Import _ -> ((if List.mem Nli.Sendable vi.attrs then Mty.Sendable else Local), nli_path ctx.import_names path ml)
            | `User _ -> (Mty.Local, path @ [ ml ])
          in
          let m = set_top md w in
          let wt = if top_of m = Some Local then Some (Free (String.concat "." full, Ty.to_string e.ty), site_of e) else None in
          (m, wt)
      | Unknown -> (Mty.plain e.ty, None))
  | _ -> mtyw ctx sc e

(* the grade of an expression: an Unsafe node is Sendable (07 §9) *)
and grade ctx sc (e : expr) =
  match (e.e, denot_of sc e) with
  | Unsafe _, _ | Var _, Local { kind = KAssumed _; _ } -> Grade.Sendable
  | _ -> Grade.of_mty ~flagged:sc.sflag ctx.genv ~inside:sc.sinside ~rigid:sc.srigid (fst (mtyw ctx sc e))

(* Free variables of [e] relative to [sc]: a local whose binder was made after [start] is bound
   inside. Each with its capture record and, for a top-level user value whose arrow is Local, its
   def path. *)
and free_vars ctx ~start sc (e : expr) : (capture * string list option) list =
  let acc = ref [] and seen = Hashtbl.create 8 in
  let add key (x : expr) sc name binder =
    if not (Hashtbl.mem seen key) then (
      Hashtbl.replace seen key ();
      let m, _ = var_scheme ctx sc x in
      let m = inst m x.ty in
      let g =
        match denot_of sc x with
        | Local { kind = KAssumed _; _ } -> Grade.Sendable
        | _ -> Grade.of_mty ~flagged:sc.sflag ctx.genv ~inside:sc.sinside ~rigid:sc.srigid m
      in
      let via =
        match (denot_of sc x, top_of m) with
        | Top p, Some Local when Hashtbl.mem ctx.defs p && not (match Hashtbl.find_opt ctx.sealed p with Some (mm, _) -> not (is_prefix mm sc.sinside) | None -> false) -> Some p
        | _ -> None
      in
      acc := ({ name; ty = Ty.to_string x.ty; first = site_of x; binder; grade = g }, via) :: !acc)
  in
  let rec walk sc (x : expr) =
    match x.e with
    | Unsafe _ -> ()
    | Var { ml; path; _ } -> (
        match denot_of sc x with
        | Local b when b.uid <= start -> add (`L b.uid) x sc (display_local ml b.bsite) b.bsite
        | Local _ -> ()
        | Top p ->
            let bsite = match Hashtbl.find_opt ctx.defs p with Some (DFn { fn; _ }) -> Some (fn.body.loc, parent fn.body.path) | Some (DVal { vsite; _ }) -> Some vsite | None -> None in
            add (`T p) x sc (String.concat "." p) bsite
        | Nli vi ->
            let full =
              match vi.origin with
              | `Prelude -> nli_path (Lazy.force prelude_names) path ml
              | `Import _ -> nli_path ctx.import_names path ml
              | `User _ -> path @ [ ml ]
            in
            add (`N full) x sc (String.concat "." full) None
        | Unknown -> add (`U (path, ml)) x sc (String.concat "." (path @ [ ml ])) None)
    | _ -> List.iter (fun (sc', y) -> walk sc' y) (children ctx sc x)
  in
  walk sc e;
  List.rev !acc

and mode_of_caps caps =
  match List.find_opt (fun ((c : capture), _) -> c.grade <> Grade.Sendable) caps with
  | Some (c, via) -> (Mty.Local, Some ((match via with Some p -> Via p | None -> Free (c.name, c.ty)), c.first))
  | None -> (Mty.Sendable, None)

(* Each child of [e] with its scope. *)
and children ctx sc (e : expr) : (scope * expr) list =
  let same xs = List.map (fun x -> (sc, x)) xs in
  match e.e with
  | Lit _ | Var _ | Todo _ | Unreachable | Omit -> []
  | Ctor { args; _ } | List args | Tuple args | Do args -> same args
  | App (x, xs) -> same (x :: xs)
  | Record (fs, _) -> same (List.map snd fs)
  | Update (x, fs, _) -> same (x :: List.map snd fs)
  | Field (x, _, _, _) | Deref x | Ref x | Coerce (x, _) | Assert (x, _) | Assume x | Unsafe (x, _) -> same [ x ]
  | RuntimeCheck (_, p, k) -> same [ p; k ]
  | If (a, b, c) -> same [ a; b; c ]
  | Set (a, b) | Div (a, b) | Rem (a, b) | SetField (a, _, b, _) -> same [ a; b ]
  | Lambda (ps, b) ->
      let at = e.path and exclude = [ b.path ] in
      [ (push sc (List.map (fun (n, t) -> mk ~ty:t n (find_site ctx ~at ~exclude n) KPlain) ps), b) ]
  | Let (bs, body) ->
      let exclude = body.path :: List.map (fun (_, (x : expr)) -> x.path) bs in
      let rec go sc seen = function
        | [] -> [ (sc, body) ]
        | (p, (x : expr)) :: rest ->
            let kinds =
              match p with
              | PVar n ->
                  let kind =
                    match x.e with
                    | Unsafe (op, _) -> KAssumed (lazy (fst (mtyw ctx sc op)))
                    | Var _ when (match denot_of sc x with Top _ | Nli _ | Local { kind = KScheme _; _ } -> true | _ -> false) ->
                        (* an alias of a top-level or .nli value, or of such an alias, keeps its scheme,
                           (sendable a) flags intact, instantiated at each occurrence *)
                        KScheme (lazy (var_scheme ctx sc x))
                    | _ -> KBound (lazy (mtyw ctx sc x))
                  in
                  [ (n, kind) ]
              | _ -> pat_kinds ctx (Some (lazy (fst (mtyw ctx sc x)))) p
            in
            let tys = pat_tys x.ty p in
            let bs =
              List.map
                (fun (n, k) -> mk ?ty:(List.assoc_opt n tys) n (find_site ctx ~nth:(List.length (List.filter (( = ) n) seen)) ~at:e.path ~exclude n) k)
                kinds
            in
            (gen_scope ctx sc x, x) :: go (push sc bs) (seen @ List.map fst kinds) rest
      in
      go sc [] bs
  | LetQ { binds; body; _ } ->
      let exclude = body.path :: List.map (fun (_, (x : expr), _) -> x.path) binds in
      let rec go sc seen = function
        | [] -> [ (sc, body) ]
        | (p, x, _) :: rest ->
            let kinds = pat_kinds ctx None p in
            let bs =
              List.map
                (fun (n, k) -> mk n (find_site ctx ~nth:(List.length (List.filter (( = ) n) seen)) ~at:e.path ~exclude n) k)
                kinds
            in
            (sc, x) :: go (push sc bs) (seen @ List.map fst kinds) rest
      in
      go sc [] binds
  | Letrec (fs, body) ->
      let exclude = body.path :: List.map (fun (_, _, _, (b : expr)) -> b.path) fs in
      let cells =
        List.map (fun (_, ps, _, (b : expr)) -> { rmode = Mty.Sendable; rwit = None; rparams = List.map snd ps; rret = b.ty }) fs
      in
      (* labelled as the letrec's [Ty.lbl list] says (a letrec optional has
         no default, so its body type is the option; modes do not depend on labels) *)
      let members =
        List.map2
          (fun (n, ps, ls, (b : expr)) c ->
            let ty = if List.compare_lengths ls ps = 0 then Ty.larrows (List.combine ls (List.map snd ps)) b.ty else Ty.arrows (List.map snd ps) b.ty in
            mk ~ty n (find_site ctx ~at:e.path ~exclude n) (KRec c))
          fs cells
      in
      let sc' = push sc members in
      let mscope (_, ps, _, (b : expr)) =
        let at = parent b.path and exclude = [ b.path ] in
        push (gen_scope ctx sc' b) (List.map (fun (n, t) -> mk ~ty:t n (find_site ctx ~at ~exclude n) KPlain) ps)
      in
      let rec loop () =
        let changed =
          List.fold_left2
            (fun ch ((_, ps, _, b) as f) c ->
              match ps with
              | [] -> ch
              | _ ->
                  let start = !counter in
                  let msc = mscope f in
                  let m, w = mode_of_caps (free_vars ctx ~start msc b) in
                  let ch = ch || m <> c.rmode in
                  c.rmode <- m;
                  c.rwit <- w;
                  ch)
            false fs cells
        in
        if changed then loop ()
      in
      loop ();
      List.map (fun ((_, _, _, b) as f) -> (mscope f, b)) fs @ [ (sc', body) ]
  | Match (s, cls) ->
      (sc, s)
      :: List.concat_map
           (fun (cl : clause) ->
             let exclude = cl.body.path :: Option.to_list (Option.map (fun (g : expr) -> g.path) cl.guard) in
             let at = parent cl.body.path in
             let kinds = pat_kinds ctx (Some (lazy (fst (mtyw ctx sc s)))) cl.pat in
             let tys = pat_tys s.ty cl.pat in
             let csc = push sc (List.map (fun (n, k) -> mk ?ty:(List.assoc_opt n tys) n (find_site ctx ~at ~exclude n) k) kinds) in
             (match cl.guard with Some g -> [ (csc, g) ] | None -> []) @ [ (csc, cl.body) ])
           cls
  | Parallel { pool; binds; body } ->
      let exclude = body.path :: pool.path :: List.map (fun (_, (x : expr)) -> x.path) binds in
      let names = List.map (fun (n, (x : expr)) -> mk ~ty:x.ty n (find_site ctx ~at:e.path ~exclude n) (KBound (lazy (mtyw ctx sc x)))) binds in
      ((sc, pool) :: List.map (fun (_, x) -> (sc, x)) binds) @ [ (push sc names, body) ]

(* Pattern binders: each binder's Mty is projected from the scrutinee's Mty,
   lazily (a tuple, list or option component, a constructor payload or record field of a user type at
   the written type instantiated, flags kept); a projection the shapes do not allow, a row tag and an
   or-pattern are plain of the occurrence type. *)
and pat_kinds ctx (pos : Mty.t Lazy.t option) (p : pat) : (string * kind) list =
  match pos with
  | None -> List.map (fun (n, _) -> (n, KPlain)) (pat_proj ctx p (fun m -> Some m))
  | Some pos -> List.map (fun (n, g) -> (n, KProj (lazy (g (Lazy.force pos))))) (pat_proj ctx p (fun m -> Some m))

(* the receiver's arguments for every declaration parameter the payload does not flag: a flagged one
   stays a flagged variable, so its instance is graded where the binder is applied (Send's site 1),
   even when the scrutinee's type is concrete (as Send's field_scheme for a field access) *)
and unflagged_binds dparams args m =
  let fl = List.filter_map (fun (id, f) -> if f then Some id else None) (var_ids [] m) in
  List.filter (fun (id, _) -> not (List.mem id fl)) (List.combine dparams args)

and pat_proj ctx (p : pat) (get : Mty.t -> Mty.t option) : (string * (Mty.t -> Mty.t option)) list =
  let ( >> ) g f m = Option.bind (g m) f in
  let never _ = None in
  let elem = function Mty.Con ({ modpath = []; name = "list" }, [ m ]) -> Some m | _ -> None in
  match p with
  | PWild | PLit _ -> []
  | PVar n -> [ (n, get) ]
  | PTuple ps ->
      List.concat
        (List.mapi
           (fun i q ->
             pat_proj ctx q
               (get >> function Mty.Tuple ms when List.length ms = List.length ps -> List.nth_opt ms i | _ -> None))
           ps)
  | PCtor (c, ps, false, _, _) ->
      List.concat
        (List.mapi
           (fun i q ->
             pat_proj ctx q
               (get >> function
                | Mty.Con (path, args) -> (
                    match ctor_args ctx path c with
                    | Some (dparams, ms) when List.length ms = List.length ps && List.length dparams = List.length args ->
                        (let m = List.nth ms i in Some (Mty.subst_keep (unflagged_binds dparams args m) m))
                    | _ -> None)
                | _ -> None))
           ps)
  | PCtor (_, ps, true, _, _) -> List.concat_map (fun q -> pat_proj ctx q never) ps
  | PList ps -> List.concat_map (fun q -> pat_proj ctx q (get >> elem)) ps
  | PCons (a, b) -> pat_proj ctx a (get >> elem) @ pat_proj ctx b get
  | PRecord (fs, _) ->
      List.map
        (fun (f, v, _) ->
          ( v,
            get >> function
            | Mty.Con (path, args) -> (
                match field_of ctx path f with
                | Some (dparams, m) when List.length dparams = List.length args -> Some (Mty.subst_keep (unflagged_binds dparams args m) m)
                | _ -> None)
            | _ -> None ))
        fs
  | PAs (q, n) -> pat_proj ctx q get @ [ (n, get) ]
  | POr (q :: _) -> pat_proj ctx q never
  | POr [] -> []

(* The moded type of an expression and the witness of a Local top arrow. *)
(* (: e (sendable T)) is checked by Send, then assumed (07 §2.3): the written Mty *)
and mtyw ctx sc (e : expr) : Mty.t * wit =
  match assumed ctx ~inside:sc.sinside e with Some m -> (m, None) | None -> mtyw_raw ctx sc e

and assumed ctx ~inside (e : expr) =
  match Hashtbl.find_opt ctx.annots (e.loc, e.path) with
  | Some w when is_sendable_ty w -> Some (ow ctx ~inside w e.ty)
  | _ -> None

and mtyw_raw ctx sc (e : expr) : Mty.t * wit =
  let plain = (Mty.plain e.ty, None) in
  let scope_of x = match List.find_opt (fun (_, y) -> y == x) (children ctx sc e) with Some (s, _) -> s | None -> sc in
  match e.e with
  | Var _ ->
      let m, w = var_scheme ctx sc e in
      (inst m e.ty, w)
  | Lambda ([], _) -> plain
  | Lambda (ps, b) ->
      let md, w = mode_of_caps (free_vars ctx ~start:!counter sc e) in
      let r, _ = mtyw ctx (scope_of b) b in
      (Mty.Arrow (md, List.map (fun (_, t) -> Mty.plain t) ps, r), w)
  | App (f, args) -> app ctx sc e f args
  | If (_, a, b) -> join_all ctx [ (a, mtyw ctx sc a); (b, mtyw ctx sc b) ]
  | Match (_, cls) ->
      let ch = children ctx sc e in
      let sc_of x = match List.find_opt (fun (_, y) -> y == x) ch with Some (s, _) -> s | None -> sc in
      join_all ctx (List.map (fun (cl : clause) -> (cl.body, mtyw ctx (sc_of cl.body) cl.body)) cls)
  | Let (_, body) | LetQ { body; _ } | Letrec (_, body) | Parallel { body; _ } -> mtyw ctx (scope_of body) body
  | Do xs -> ( match List.rev xs with x :: _ -> mtyw ctx sc x | [] -> plain)
  | RuntimeCheck (_, _, k) -> mtyw ctx sc k
  | Unsafe (x, _) -> (set_top Mty.Sendable (fst (mtyw ctx sc x)), None)
  | Tuple xs ->
      let ms = List.map (mtyw ctx sc) xs in
      (Mty.Tuple (List.map fst ms), List.find_map (fun (m, w) -> if top_of m = Some Local then w else None) ms)
  | List [] -> plain
  | List xs -> (
      let m, w = join_all ctx (List.map (fun x -> (x, mtyw ctx sc x)) xs) in
      match Mty.plain e.ty with Mty.Con (p, [ _ ]) -> (Mty.Con (p, [ m ]), w) | _ -> plain)
  | Ref x -> (
      match Mty.plain e.ty with Mty.Con (p, [ _ ]) -> (Mty.Con (p, [ fst (mtyw ctx sc x) ]), None) | _ -> plain)
  | Deref x -> ( match fst (mtyw ctx sc x) with Mty.Con ({ modpath = []; name = "ref" }, [ m ]) -> (m, None) | _ -> plain)
  | Ctor { ml; args; row_tag = false; _ } -> (
      match Ty.repr e.ty with
      | TCon (p, _) -> (
          match ctor_args ctx p ml with
          | Some (dparams, ms) when List.length ms = List.length args ->
              let bs = List.concat (List.map2 (fun d a -> Mty.bind d (fst (mtyw ctx sc a))) ms args) in
              (structural e.ty dparams (join_binds ctx ~at:e ~name:(param_name dparams) bs), None)
          | _ -> plain)
      | _ -> plain)
  | Record (fs, _) -> (
      match Ty.repr e.ty with
      | TCon (p, _) ->
          let dps = dparams_of ctx p in
          (structural e.ty dps (join_binds ctx ~at:e ~name:(param_name dps) (field_binds ctx sc p fs)), None)
      | _ -> plain)
  | Update (x, fs, _) -> (
      match Ty.repr e.ty with
      | TCon (p, _) ->
          let dps = dparams_of ctx p in
          let from_x =
            match fst (mtyw ctx sc x) with
            | Mty.Con (q, ms) when q = p && List.length ms = List.length dps -> List.combine dps ms
            | _ -> []
          in
          (structural e.ty dps (join_binds ctx ~at:e ~name:(param_name dps) (field_binds ctx sc p fs @ from_x)), None)
      | _ -> plain)
  | Field (x, f, _, _) -> (
      match Ty.repr x.ty with
      | TCon (p, _) -> (
          match field_of ctx p f with
          | Some (dps, fm) ->
              let s =
                match fst (mtyw ctx sc x) with
                | Mty.Con (q, ms) when q = p && List.length ms = List.length dps -> List.combine dps ms
                | _ -> ( match Mty.plain x.ty with Mty.Con (_, ms) when List.length ms = List.length dps -> List.combine dps ms | _ -> [])
              in
              (Mty.subst_keep s fm, None)
          | None -> plain)
      | _ -> plain)
  | _ -> plain

and dparams_of ctx p = match decl_of ctx p with Some d -> d.dparams | None -> []

and field_binds ctx sc p fs =
  List.concat_map
    (fun (f, (x : expr)) -> match field_of ctx p f with Some (_, fm) -> Mty.bind fm (fst (mtyw ctx sc x)) | None -> [])
    fs

(* [(f e1 .. ek)]: the callee's arity from its Mty (n-ary from the written type for user fns and
   .nli items); fewer arguments is a closure of mode mode(f) ⊔ g(e1) ⊔ .. ⊔ g(ek) over the
   remaining parameters; a saturated call is the result, instantiated from the arguments' Mtys
   and then the occurrence type; extra arguments apply the result. *)
and app ctx sc (e : expr) (f : expr) (args : expr list) : Mty.t * wit =
  let scheme, wf = var_scheme ctx sc f in
  let m =
    match scheme with
    | Mty.Arrow (_, ps, _) ->
        let bs = List.concat (List.map2 (fun p a -> Mty.bind p (fst (mtyw ctx sc a))) (take (List.length args) ps) (take (List.length ps) args)) in
        Mty.subst_keep (join_binds ctx ~at:e ~name:(var_name scheme) bs @ Mty.bind scheme (Mty.plain f.ty)) scheme
    | m -> inst m f.ty
  in
  let rec go m wit (args : expr list) =
    match (args, m) with
    | [], _ -> (m, wit)
    | _, Mty.Arrow (md, ps, r) ->
        let n = List.length ps and k = List.length args in
        if k < n then
          let local_arg = List.find_opt (fun a -> grade ctx sc a <> Grade.Sendable) args in
          let mode = jmode md (if local_arg = None then Sendable else Local) in
          let wit =
            if md = Local then wit
            else
              match local_arg with
              | Some a ->
                  let name =
                    match (a.e, denot_of sc a) with
                    | Var { ml; _ }, Local b -> display_local ml b.bsite
                    | Var { ml; path; _ }, _ -> String.concat "." (path @ [ ml ])
                    | _ -> "an argument"
                  in
                  Some (Free (name, Ty.to_string a.ty), site_of a)
              | None -> None
          in
          (Mty.Arrow (mode, drop k ps, r), wit)
        else go r None (drop n args)
    | _ -> (Mty.plain e.ty, None)
  in
  go m wf args

and join_all ctx (items : (expr * (Mty.t * wit)) list) : Mty.t * wit =
  match items with
  | [] -> invalid_arg "Mode.join_all"
  | (_, first) :: rest ->
      List.fold_left
        (fun (am, aw) ((x : expr), (m, w)) ->
          match Mty.join ~variance:ctx.variance am m with
          | Ok j -> (j, if top_of am <> Some Local && top_of m = Some Local then w else aw)
          | Error f ->
              record_conflict ctx x f ("the branches of this expression instantiate " ^ Ty.to_string x.ty ^ " with incompatible modes");
              (am, aw))
        first rest

(* ---------- the context ---------- *)

let make genv (f : file) : ctx =
  let tydefs = Tydefs.make f in
  let vt = Variance.table tydefs in
  let import_names = Hashtbl.create 16 in
  List.iter (fun (i : import) -> names_of ~modpath:(String.split_on_char '.' i.imodule) i.iitems import_names) f.imports;
  let ctx =
    { genv; variance = (fun p -> if Ty.is_abstract p then [] else Variance.of_type vt p); tydefs; written = Hashtbl.create 16; defs = Hashtbl.create 32;
      info = Hashtbl.create 32; sealed = Hashtbl.create 8; params = Hashtbl.create 8; import_names; fbinders = f.binders; conf = ref [];
      conf_seen = Hashtbl.create 8; let_gen = Hashtbl.create 16; expand = Mty.expander f; annots = Hashtbl.create 16 }
  in
  List.iter (fun (k, w) -> Hashtbl.replace ctx.annots k w) f.annots;
  (* by node (as Vc's predicate names): two entries for one node with different variables is a broken
     invariant, never a choice *)
  List.iter
    (fun ((x : expr), ids) ->
      let k = (x.loc, x.path) in
      let entries = Option.value (Hashtbl.find_opt ctx.let_gen k) ~default:[] in
      match List.find_opt (fun (y, _) -> y == x) entries with
      | Some (_, ids') when ids' <> ids ->
          failwith
            (Printf.sprintf "internal error: let initialiser at %s:%d:%d generalises two variable sets" x.loc.file
               x.loc.start.line x.loc.start.col)
      | Some _ -> ()
      | None -> Hashtbl.replace ctx.let_gen k ((x, ids) :: entries))
    f.let_gen;
  let declared ~inside ~into items wty (scheme : Ty.scheme) =
    lazy (Mty.requalify ~names:(sig_type_names items) ~into (ow ctx ~inside wty scheme.body))
  in
  let seal m = function
    | Some items ->
        List.iter
          (function
            | SigVal (n, scheme, { wty; _ }) -> Hashtbl.replace ctx.sealed (m @ [ n ]) (m, declared ~inside:m ~into:m items wty scheme)
            | _ -> ())
          items
    | None -> ()
  in
  let param m (x, _, items) =
    List.iter
      (function
        | SigVal (n, scheme, { wty; _ }) ->
            Hashtbl.replace ctx.params (m @ [ x; n ]) (declared ~inside:m ~into:(param_path m x) items wty scheme)
        | _ -> ())
      items
  in
  let todo () = { tm = Mty.Sendable; twit = None; state = `Todo } in
  let rec go mp tops =
    List.iter
      (function
        | TFn fs ->
            let members = List.map (fun (fn : fn) -> (mp @ [ fn.name ], fn)) fs in
            List.iter
              (fun (p, fn) ->
                Hashtbl.replace ctx.defs p (DFn { fn; finside = mp; members });
                Hashtbl.replace ctx.info p (todo ()))
              members
        | TMeasure fn ->
            let p = mp @ [ fn.name ] in
            Hashtbl.replace ctx.defs p (DFn { fn; finside = mp; members = [ (p, fn) ] });
            Hashtbl.replace ctx.info p (todo ())
        | TVal { name; ty; rty; body; _ } ->
            let p = mp @ [ name ] in
            Hashtbl.replace ctx.defs p (DVal { vname = name; vty = ty; rty; vbody = body; vinside = mp; vsite = (body.loc, parent body.path) });
            Hashtbl.replace ctx.info p (todo ())
        | TType ds -> List.iter (fun (d : Ast.tydecl) -> Hashtbl.replace ctx.written { Ty.modpath = mp; name = d.tname.name } d) ds
        | TModule { name; sg; body; _ } ->
            go (mp @ [ name ]) body;
            seal (mp @ [ name ]) sg
        | TFunctor { name; sg; body; params; _ } ->
            go (mp @ [ name ]) body;
            seal (mp @ [ name ]) sg;
            List.iter (param (mp @ [ name ])) params
        | _ -> ())
      tops
  in
  go [] f.tops;
  ctx

let top_mode ctx p =
  match info ctx p with
  | Some i -> { mode = i.tm; witness = Option.map fst i.twit }
  | None -> { mode = Local; witness = None }

(* site 6 (Send): a top-level value's implementation Mty by def path, the moded type its own module
   sees *)
let impl_mty ctx p =
  match (Hashtbl.find_opt ctx.defs p, info ctx p) with
  | Some (DFn { fn; _ }), Some i -> Some (fn_mty ctx ~inside:(parent p) fn i.tm)
  | Some (DVal { vty; rty; _ }), Some i -> (
      match ow ctx ~inside:(parent p) rty vty with Mty.Arrow (_, ps, r) -> Some (Mty.Arrow (i.tm, ps, r)) | m -> Some m)
  | _ -> None

let sig_mty ctx ~inside ~into items wty (scheme : Ty.scheme) =
  Mty.requalify ~names:(sig_type_names items) ~into (ow ctx ~inside wty scheme.body)

let chain ctx p =
  let name p = "`" ^ String.concat "." p ^ "`" in
  match info ctx p with
  | Some { tm = Sendable; _ } -> (name p ^ " is sendable", [])
  | _ ->
      let rec links p seen =
        match Option.bind (info ctx p) (fun i -> i.twit) with
        | Some (Via q, s) when not (List.mem q seen) ->
            let parts, sites = links q (q :: seen) in
            (name q :: parts, s :: sites)
        | Some (Via q, s) -> ([ name q ], [ s ])
        | Some (Free (n, ty), s) -> ([ "`" ^ n ^ " : " ^ ty ^ "`" ], [ s ])
        | None -> ([], [])
      in
      let parts, sites = links p [ p ] in
      let msg = name p ^ " is local" ^ match parts with [] -> "" | _ -> ": it mentions " ^ String.concat ", which mentions " parts in
      (Diag.normalise_message msg, sites)

let captures ctx sc e = List.map fst (free_vars ctx ~start:!counter sc e)
let mty ctx sc e = fst (mtyw ctx sc e)
let conflicts ctx = List.rev_map (fun ((l, p), f, msg) -> (l, p, f, msg)) !(ctx.conf)

let iter ctx (f : file) cb =
  let rec visit sc e =
    cb sc e;
    List.iter (fun (sc', x) -> visit sc' x) (children ctx sc e)
  in
  let empty mp = { binders = []; sinside = mp; srigid = []; sgen = []; sflag = [] } in
  let rec go mp tops =
    List.iter
      (function
        | TFn fs -> List.iter (fun (fn : fn) -> visit (fn_scope ctx mp fn) fn.body) fs
        | TMeasure fn -> visit (fn_scope ctx mp fn) fn.body
        | TVal { ty; rty; body; _ } -> visit (val_scope ctx mp ty rty) body
        | TTest (_, body) | TTestIo (_, body) -> visit (empty mp) body
        | TProperty { binds; body; _ } ->
            List.iter (fun (_, x) -> visit (empty mp) x) binds;
            visit (push (empty mp) (List.map (fun (n, _) -> mk n None KPlain) binds)) body
        | TModule { name; body; _ } | TFunctor { name; body; _ } -> go (mp @ [ name ]) body
        | _ -> ())
      tops
  in
  go [] f.tops

(* ---------- for Send ---------- *)

let scheme ctx sc e = fst (var_scheme ctx sc e)

(* an .nli value's scheme variables by the names its written type gives them (par.nli's [b]):
   the written type zipped with the scheme body, as [Mty.of_written] zips them *)
let written_names (w : Ast.ty) (t : Ty.t) =
  let acc = ref [] in
  let rec peel n (t : Ty.t) =
    if n = 0 then Some ([], t)
    else match Ty.repr t with TArrow (_, a, r) -> Option.map (fun (ps, rest) -> (a :: ps, rest)) (peel (n - 1) r) | _ -> None
  in
  let rec go (w : Ast.ty) (t : Ty.t) =
    let t = Ty.repr t in
    match (w, t) with
    | (TRefine (_, w, _) | TSendable w), _ -> go w t
    | TVar n, TVar { contents = Unbound (id, _) } -> if not (List.mem_assoc id !acc) then acc := (id, n) :: !acc
    | TArrow (args, r), _ -> (
        match peel (List.length args) t with
        | Some (ps, rest) when args <> [] -> List.iter2 (fun (_, w) p -> go w p) args ps; go r rest
        | _ -> ())
    | TName (_, _, args), TCon (_, targs) when List.length args = List.length targs -> List.iter2 go args targs
    | TTuple ws, TTuple ts when List.length ws = List.length ts -> List.iter2 go ws ts
    | TResult (w, RowType e), TCon (_, [ x; y ]) -> go w x; go e y
    | _ -> ()
  in
  go w t;
  !acc

let var_name_at sc (e : expr) m id =
  let written =
    match denot_of sc e with
    | Nli { wty = Some w; scheme; _ } -> List.assoc_opt id (written_names w scheme.body)
    | _ -> None
  in
  match written with Some n -> n | None -> var_name m id
let variance ctx = ctx.variance

let locals sc =
  let seen = Hashtbl.create 8 in
  List.filter_map
    (fun b ->
      if Hashtbl.mem seen b.bml then None
      else (
        Hashtbl.replace seen b.bml ();
        Option.map (fun t -> (display_local b.bml b.bsite, t)) b.bty))
    sc.binders

let local_name ctx ~at ml = display_local ml (find_site ctx ~at ~exclude:[] ml)

type denotation =
  | DLocal of { name : string; binder : (Loc.span * int list) option; param : bool }
  | DTop of string list
  | DNli of { qname : string list; prelude : bool }
  | DOther

let denot ctx sc (e : expr) =
  match (e.e, denot_of sc e) with
  | Var { ml; _ }, Local b -> DLocal { name = display_local ml b.bsite; binder = b.bsite; param = (match b.kind with KParam _ -> true | _ -> false) }
  | Var _, Top p -> DTop p
  | Var { ml; path; _ }, Nli vi -> (
      match vi.origin with
      | `Prelude -> DNli { qname = nli_path (Lazy.force prelude_names) path ml; prelude = true }
      | `Import _ -> DNli { qname = nli_path ctx.import_names path ml; prelude = false }
      | `User _ -> DNli { qname = path @ [ ml ]; prelude = false })
  | _ -> DOther

let mty_unassumed ctx sc e = fst (mtyw_raw ctx sc e)
let ctor_decl = ctor_args
let field_decl = field_of
let expand ctx = ctx.expand

let prelude_qname (e : expr) =
  match e.e with
  | Var { ml; path; def = None; nli = Some { origin = `Prelude; _ }; _ } -> Some (nli_path (Lazy.force prelude_names) path ml)
  | _ -> None
