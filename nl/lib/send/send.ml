(* The send pass (spec 07 §6, §9, §13): requirement sites 1, 3 and 4, the flow check (which covers
   site 2 and site 5), site 6 (module boundaries) and the mode conflicts of [Mode]. See send.mli. *)

open Tast

type st = {
  ctx : Mode.ctx;
  genv : Grade.env;
  mutable out : Diag.t list;
  heads : (Loc.span * int list, unit) Hashtbl.t;  (* callee occurrences handled at their call *)
  inits : (int list, expr) Hashtbl.t;  (* a let initialiser by its path *)
  mutable mismatches : (expr * string) list;  (* site 1's argument bindings with no join *)
  pushed : (Loc.span * int list, (expr * Mty.t * place) list) Hashtbl.t;
      (* the flow target of a node (by identity), set by its parent before Mode.iter reaches it *)
  lost : (Loc.span * int list, expr list) Hashtbl.t;
      (* Var occurrences whose (sendable a) flags at let-generalised variables a flow settled: carried
         by the target, or lost (send/mode-mismatch); site 1 skips them *)
  forms : (int list, Sexp.t) Hashtbl.t;  (* the expanded source by path: written types' spans *)
  annots : (Loc.span * int list, Ast.ty) Hashtbl.t;  (* Tast.file.annots *)
  wf : (int list * string, unit) Hashtbl.t;  (* site 4 reports, once per type node *)
  mutable fibers : (expr * string) list;
      (* lambdas written directly as arguments of an Eio.Fiber primitive or of Eio.Clock.with-timeout?,
         with its name (par-in-fiber) *)
  fiber_seen : (Loc.span * int list, unit) Hashtbl.t;  (* par-in-fiber reports, once per node *)
  fns : (int list * fn) list;  (* every top-level fn by its form path *)
}

(* Where a value flows, for messages: "the closure <into> captures ..", "<owner> requires
   (sendable (-> ...))", "a `T` <kind> would lose that requirement". *)
and place = { into : string; owner : string; kind : string }

let emit st d = st.out <- d :: st.out
let parent p = match List.rev p with _ :: r -> List.rev r | [] -> []
let rec take n l = if n = 0 then [] else match l with [] -> [] | x :: l -> x :: take (n - 1) l
let rec drop n l = if n = 0 then l else match l with [] -> [] | _ :: l -> drop (n - 1) l
let top_of = function Mty.Arrow (m, _, _) -> Some m | _ -> None
let grade st sc m = Grade.of_mty ~flagged:(Mode.flagged sc) st.genv ~inside:(Mode.inside sc) ~rigid:(Mode.rigid sc) m
let hint ?(cls = Diag.Local) title = { Diag.title; applicability = Hint; kind = None; cls; edits = [] }

let maybe ~(at : expr) title replace =
  { Diag.title; applicability = Maybe; kind = None; cls = Local; edits = [ Replace { file = at.loc.file; path = at.path; replace } ] }

let rec var_ids acc = function
  | Mty.Var (id, fl) -> if List.mem_assoc id acc then acc else acc @ [ (id, fl) ]
  | Arrow (_, ps, r) -> var_ids (List.fold_left var_ids acc ps) r
  | Con (_, ts) | Tuple ts -> List.fold_left var_ids acc ts

let ids m = List.map fst (var_ids [] m)
let flagged m = List.filter_map (fun (id, fl) -> if fl then Some id else None) (var_ids [] m)

(* how a value is named in a message *)
let name_of st sc (e : expr) =
  match Mode.denot st.ctx sc e with
  | DLocal { name; _ } -> Some name
  | DTop p -> Some (String.concat "." p)
  | DNli { qname; _ } -> Some (String.concat "." qname)
  | DOther -> None


(* An expression as nl text, for a fix's edit; [None] when a part has no simple spelling. *)
let show st sc (e : expr) =
  let exception No in
  let rec go (e : expr) =
    let app h xs = "(" ^ String.concat " " (h :: List.map go xs) ^ ")" in
    match e.e with
    | Var _ -> ( match name_of st sc e with Some n -> n | None -> raise No)
    | Lit (LInt n) -> string_of_int n
    | Lit (LBool b) -> string_of_bool b
    | Lit (LString s) -> Printf.sprintf "%S" s
    | Lit LUnit -> "()"
    | Ctor { ml; args = []; _ } -> ml
    | Ctor { ml; args; _ } -> app ml args
    | App (g, xs) -> app (go g) xs
    | Tuple xs -> app "tuple" xs
    | List xs -> "[" ^ String.concat " " (List.map go xs) ^ "]"
    | Deref x -> app "deref" [ x ]
    | Field (x, f, _, fp) -> "(. " ^ go x ^ " " ^ String.concat "." (fp @ [ f ]) ^ ")"
    | _ -> raise No
  in
  try Some (go e) with No -> None

(* how a callee is named: its name, else its source text (a field access), else "this function" *)
let callee st sc f =
  match name_of st sc f with Some n -> n | None -> ( match show st sc f with Some s -> s | None -> "this function")

(* [e] mentions the local displayed [name] (a free variable of [e]) *)
let mentions st sc name (e : expr) = List.exists (fun (c : Mode.capture) -> c.name = name) (Mode.captures st.ctx sc e)

let var_name = Mode.var_name

let child (s : Sexp.t option) i = match s with Some { node = List (_, l); _ } -> List.nth_opt l i | _ -> None

(* Every subterm of a written type, with its node when known, zipped with its [Ty] as [Mty.zip]
   does (an alias is not entered: its own declaration is checked where it is written). *)
let rec written_nodes (w : Ast.ty) (s : Sexp.t option) (t : Ty.t) acc =
  let t = Ty.repr t in
  let acc = (w, s, t) :: acc in
  match (w, t) with
  | TRefine (_, w', _), _ -> written_nodes w' (child s 2) t acc
  | TSendable w', _ -> written_nodes w' (child s 1) t acc
  | TArrow (args, r), _ -> (
      let rec peel n (t : Ty.t) =
        if n = 0 then Some ([], t)
        else match Ty.repr t with TArrow (_, a, r) -> Option.map (fun (ps, rest) -> (a :: ps, rest)) (peel (n - 1) r) | _ -> None
      in
      match peel (List.length args) t with
      | Some (ps, rest) ->
          let acc =
            List.fold_left
              (fun acc (i, ((x, w), p)) ->
                let node = child s (i + 1) in
                written_nodes w (if x = None then node else child node 2) p acc)
              acc
              (List.mapi (fun i x -> (i, x)) (List.combine args ps))
          in
          written_nodes r (child s (List.length args + 1)) rest acc
      | None -> acc)
  | TName (_, n, args), TCon (p, targs) when p.name = n && List.length args = List.length targs && not (Ty.is_abstract p) ->
      List.fold_left (fun acc (i, (w, t)) -> written_nodes w (child s (i + 1)) t acc) acc (List.mapi (fun i x -> (i, x)) (List.combine args targs))
  | TTuple ws, TTuple ts when List.length ws = List.length ts ->
      List.fold_left (fun acc (i, (w, t)) -> written_nodes w (child s (i + 1)) t acc) acc (List.mapi (fun i x -> (i, x)) (List.combine ws ts))
  | TResult (w, RowType e), TCon (_, [ x; y ]) -> written_nodes e (child s 2) y (written_nodes w (child s 1) x acc)
  | TResult (w, Row _), TCon (_, x :: _) -> written_nodes w (child s 1) x acc
  | _ -> acc

(* ---------- (sendable a) on a WRITTEN variable of the enclosing fn ---------- *)

(* every top-level fn (in modules and functor bodies too) by its form path *)
let fn_forms (f : file) =
  let rec go tops =
    List.concat_map
      (function
        | TFn fs -> List.map (fun (fn : fn) -> (parent fn.body.path, fn)) fs
        | TMeasure fn -> [ (parent fn.body.path, fn) ]
        | TModule { body; _ } | TFunctor { body; _ } -> go body
        | _ -> [])
      tops
  in
  go f.tops

let rec is_prefix pre l = match (pre, l) with [], _ -> true | x :: p, y :: l -> x = y && is_prefix p l | _ -> false

(* the top-level fn whose form holds [path] (the innermost) *)
let enclosing_fn st path =
  List.fold_left
    (fun acc (fp, fn) ->
      if fp <> [] && is_prefix fp path then match acc with Some (gp, _) when List.length gp >= List.length fp -> acc | _ -> Some (fp, fn)
      else acc)
    None st.fns
  |> Option.map snd

(* the variables written in [fn]'s annotation, first-written order (parameters, then the result):
   the written name, its node and the Ty it zips with; [] when the written parameters do not line
   up (the fix is then omitted, never guessed) *)
let fn_written_vars st (fn : fn) =
  let form = Hashtbl.find_opt st.forms (parent fn.body.path) in
  if List.length fn.rparams <> List.length fn.params then []
  else
    let ps = List.mapi (fun i (w, (_, t)) -> written_nodes w (child (child (child form 2) i) 2) t []) (List.combine fn.rparams fn.params) in
    List.concat_map
      (fun l -> List.filter_map (function (Ast.TVar n, Some (s : Sexp.t), t) -> Some (n, s, t) | _ -> None) (List.rev l))
      (ps @ [ written_nodes fn.rret (child form 4) fn.ret [] ])

(* the written occurrence [t] is the local component [m] (a rigid variable or a locally abstract constant) *)
let same_var (m : Mty.t) (t : Ty.t) =
  match (m, Ty.repr t) with
  | Var (id, _), TVar { contents = Unbound (id', _) } -> id = id'
  | Var (id, _), TCon (q, []) -> Ty.is_abstract q && (not (Ty.is_arm_local q)) && Mty.abstract_id q = Some id
  | Con (p, []), TCon (q, []) -> Ty.is_abstract p && (not (Ty.is_arm_local p)) && p = q
  | _ -> false

let sendable_fix ~file ~title edits =
  { Diag.title; applicability = Maybe; kind = None; cls = Local;
    edits = List.map (fun (path, n) -> Diag.Replace { file; path; replace = "(sendable " ^ n ^ ")" }) edits }

(* the first written node of each component in [ms] in the fn holding [path]: (node path, written
   name); [None] when one is not a written variable of that fn (a let-generalised one) *)
let var_edits st ~path (ms : Mty.t list) =
  match enclosing_fn st path with
  | None -> None
  | Some fn ->
      let vs = fn_written_vars st fn in
      let one m = List.find_map (fun (n, (s : Sexp.t), t) -> if same_var m t then Some (s.path, n) else None) vs in
      let es = List.filter_map one ms in
      if es = [] || List.length es <> List.length ms then None
      else Some (List.fold_left (fun acc e -> if List.mem e acc then acc else acc @ [ e ]) [] es)

let var_fix st ~file ~path ms =
  Option.map
    (fun es ->
      let names = List.map snd es in
      sendable_fix ~file
        ~title:
          (Printf.sprintf "declare %s sendable: write %s on its written occurrence (07 §2.2)"
             (String.concat ", " (List.map (Printf.sprintf "`%s`") names))
             (String.concat ", " (List.map (Printf.sprintf "(sendable %s)") names)))
        es)
    (var_edits st ~path ms)

(* a top-level fn parameter's written type node: (x : T) is [x] at [..; i; 0], [T] at [..; i; 2];
   a parameter written as a variable gets (sendable <written name>), never the printed type *)
let param_fix st (arg : expr) binder =
  match binder with
  | Some (_, p) when p <> [] -> (
      let tpath = parent p @ [ 2 ] in
      (* a locally abstract constant parameter keeps its written name too *)
      let var_like = match Ty.repr arg.ty with TVar _ -> true | TCon (p, []) -> Ty.is_abstract p && not (Ty.is_arm_local p) | _ -> false in
      match (Hashtbl.find_opt st.forms tpath, var_like) with
      | Some { Sexp.node = Atom (_, n); _ }, true ->
          Some (sendable_fix ~file:arg.loc.file ~title:(Printf.sprintf "declare `%s` sendable: write (sendable %s) on the parameter's type" n n) [ (tpath, n) ])
      | _ ->
          let n = Ty.to_string arg.ty in
          Some
            { Diag.title = "declare the parameter's type (sendable " ^ n ^ ")"; applicability = Maybe; kind = None; cls = Local;
              edits = [ Replace { file = arg.loc.file; path = tpath; replace = "(sendable " ^ n ^ ")" } ] })
  | _ -> None
let local_component m comp = if comp = Mty.to_string m then "which is local" else "and " ^ comp ^ " is local"

(* the G-Var component of [m] that Grade found: a rigid variable of the top-level fn
   (not one a let binding generalises, 07 §5.2), or the locally abstract constant named [comp] *)
let gvar_component st sc m comp =
  let add acc c = if List.mem c acc then acc else acc @ [ c ] in
  let rec comps acc (m : Mty.t) =
    match m with
    | Var (_, false) -> add acc m
    | Var _ -> acc
    | Con (p, []) when Ty.is_abstract p -> add acc m
    | Con (_, ts) | Tuple ts -> List.fold_left comps acc ts
    | Arrow (_, ps, r) -> comps (List.fold_left comps acc ps) r
  in
  let rigid = Mode.rigid sc and gen = Mode.let_rigid sc and flagged = Mode.flagged sc in
  List.find_opt
    (fun (c : Mty.t) ->
      match c with
      | Var (id, _) -> (
          List.mem id rigid && (not (List.mem id gen))
          && match Grade.of_mty ~flagged st.genv ~inside:(Mode.inside sc) ~rigid:[ id ] m with Local (Grade.G_var, _) -> true | _ -> false)
      | Con (p, _) -> p.name = comp && (not (Ty.is_arm_local p)) && not (match Mty.abstract_id p with Some i -> List.mem i flagged | None -> false)
      | _ -> false)
    (comps [] m)

(* ---------- site 1: (sendable a) at an instantiation ---------- *)

(* prelude Mutex.with_lock/swap_lock by resolution: one criterion with the lock-body walk *)
let is_lock _st _sc f = Lock_walk.is_lock f

(* A field access's scheme: the field's written Mty with the receiver's type arguments for every
   parameter the field does not flag; a flagged one stays a flagged variable, so the instance (from
   the arguments, else the occurrence type) is graded even when the receiver's type is concrete
   (for example [(r : (maker (ref int)))], where substituting would drop the flag). *)
let field_scheme st sc (v : expr) =
  match v.e with
  | Field (x, f, _, _) -> (
      match Ty.repr x.ty with
      | TCon (p, _) -> (
          match Mode.field_decl st.ctx p f with
          | Some (dps, fm) ->
              let args =
                match Mode.mty st.ctx sc x with
                | Mty.Con (q, ms) when q = p && List.length ms = List.length dps -> ms
                | _ -> ( match Mty.plain x.ty with Mty.Con (_, ms) when List.length ms = List.length dps -> ms | _ -> [])
              in
              if args = [] && dps <> [] then None
              else
                let fl = flagged fm in
                Some (Mty.subst_keep (List.filter (fun (id, _) -> not (List.mem id fl)) (List.combine dps args)) fm)
          | None -> None)
      | _ -> None)
  | _ -> None

(* Site 1 is keyed on the callee's Mty: any occurrence whose scheme flags a variable,
   a top-level or .nli value, a let-alias of one (Mode keeps its scheme) or a parameter of a
   written demand-carrying type at its applications. *)
let site1 st sc ~(at : expr) (v : expr) (args : expr list) =
  let applies =
    match Mode.denot st.ctx sc v with
    | DTop _ | DNli _ -> true
    | DLocal { param; _ } -> args <> [] || not param
    | DOther -> args <> [] || (match v.e with Field _ -> true | _ -> false)
  in
  if applies then
      let scheme = match field_scheme st sc v with Some s -> s | None -> Mode.scheme st.ctx sc v in
      match flagged scheme with
      | [] -> ()
      | fl ->
          let variance = Mode.variance st.ctx in
          let pairs = match scheme with Mty.Arrow (_, ps, _) -> List.combine (take (List.length args) ps) (take (List.length ps) args) | _ -> [] in
          let unsafe (a : expr) = match a.e with Unsafe _ -> true | _ -> false in
          (* each argument's bindings; 07 §9: an argument that is directly an Unsafe node contributes
             none (its own bindings are waived, the other arguments' still count) *)
          let binds = List.map (fun (p, (a : expr)) -> (p, a, if unsafe a then [] else Mty.bind p (Mode.mty st.ctx sc a))) pairs in
          (* joined per variable; no join is send/mode-mismatch at the call, and the variable is not graded *)
          let joined id =
            match List.concat_map (fun (_, _, bs) -> List.filter_map (fun (i, m) -> if i = id then Some m else None) bs) binds with
            | [] -> `None
            | m :: ms -> (
                match List.fold_left (fun acc m -> Result.bind acc (fun a -> Mty.join ~variance a m)) (Ok m) ms with
                | Ok j -> `Bound j
                | Error _ -> `Conflict)
          in
          let fallback = Mty.bind scheme (Mty.plain v.ty) in
          (* bound only by Unsafe arguments: waived *)
          let waived id = List.exists (fun (p, (a : expr), _) -> unsafe a && List.mem id (ids p)) binds in
          let result_ids = match scheme with Mty.Arrow (_, _, r) -> ids r | _ -> [] in
          List.iter
            (fun id ->
                match
                  match joined id with
                  | `Bound m -> Some m
                  | `Conflict ->
                      st.mismatches <- (at, "the arguments instantiate `" ^ Mode.var_name_at sc v scheme id ^ "` with incompatible modes") :: st.mismatches;
                      None
                  | `None -> (
                      if waived id then None
                      else
                        match List.assoc_opt id fallback with
                        | Some (Mty.Var (j, _)) when args = [] && List.mem j (Mode.let_rigid sc) ->
                            (* a bare occurrence instantiated at a variable its let binding generalises:
                               Mode keeps the flag (Mty.subst_keep), so a flow that loses it is
                               send/mode-mismatch and each instance of the binding is graded here, at
                               its occurrence or application *)
                            None
                        | m -> m)
                with
                | None -> ()
                | Some m -> (
                    match grade st sc m with
                    | Grade.Sendable -> ()
                    | Local (rule, comp) ->
                        let name = Mode.var_name_at sc v scheme id in
                        let fname = callee st sc v in
                        let ty = Mty.to_string m in
                        (* the argument that carries the instance: at a parameter that is the variable itself,
                           else the first parameter mentioning it *)
                        let arg =
                          match List.find_map (fun (p, a, _) -> match p with Mty.Var (i, _) when i = id -> Some a | _ -> None) binds with
                          | Some a -> Some (a, true)
                          | None -> List.find_map (fun (p, a, _) -> if List.mem id (ids p) then Some (a, false) else None) binds
                        in
                        if is_lock st sc v && List.mem id result_ids then
                          (* the lock body's result *)
                          let body =
                            match List.nth_opt args 1 with
                            | Some ({ e = Lambda ((_ :: _ as ps), b); _ } as lam) -> Some (lam, ps, b)
                            | _ -> None
                          in
                          let primary = match (body, arg) with Some (_, _, b), _ -> b | None, Some (a, _) -> a | None, None -> at in
                          let fixes =
                            (* with_lock only: a swap_lock body returns a pair *)
                            let with_lock = match Mode.denot st.ctx sc v with DNli { qname = [ _; "with_lock" ]; _ } -> true | _ -> false in
                            match (body, m) with
                            | Some (lam, (p, _) :: _, b), Mty.Con ({ modpath = [ "Hashtbl" ]; name = "t" }, _) when with_lock ->
                                let t = Mode.local_name st.ctx ~at:lam.path p in
                                [ maybe ~at:b ("return a sendable projection: (Hashtbl.length " ^ t ^ ")") ("(Hashtbl.length " ^ t ^ ")");
                                  maybe ~at:b ("return a copy: (Hashtbl.to-list " ^ t ^ ")") ("(Hashtbl.to-list " ^ t ^ ")") ]
                            | _ -> [ hint "return a sendable projection or a copy of the guarded contents" ]
                          in
                          let fixes =
                            if rule <> Grade.G_var then fixes
                            else
                              fixes
                              @ Option.to_list
                                  (Option.bind (gvar_component st sc m comp) (fun c -> var_fix st ~file:primary.loc.file ~path:primary.path [ c ]))
                          in
                          emit st
                            (Diag.make ~code:"send/lock-escape" ~span:primary.loc ~path:primary.path ~fixes
                               ~expected:"a sendable result" ~actual:ty
                               (Printf.sprintf "the body of %s returns %s, %s (%s), so the guarded contents would escape the lock" fname ty
                                  (local_component m comp) (Grade.rule_name rule)))
                        else
                          let primary = match arg with Some (a, _) -> a | None -> at in
                          let fixes =
                            match arg with
                            | Some (a, true) -> (
                                match Mode.denot st.ctx sc a with
                                | DLocal { param = true; binder; _ } when rule = Grade.G_var || rule = Grade.G_arrow ->
                                    (* (sendable ..) can lift a type variable or an arrow, never an intrinsically local type *)
                                    Option.to_list (param_fix st a binder)
                                | _ -> [])
                            | Some (_, false) | None -> []
                          in
                          emit st
                            (Diag.make ~code:"send/not-sendable-type" ~span:primary.loc ~path:primary.path ~fixes
                               ~expected:("a sendable type for " ^ name) ~actual:ty
                               (Printf.sprintf "`%s` requires `%s` sendable, but it is instantiated with %s, %s (%s)" fname name ty
                                  (local_component m comp) (Grade.rule_name rule)))))
            fl

(* ---------- shared: captures as findings ---------- *)

let local_caps st sc e = List.filter (fun (c : Mode.capture) -> c.grade <> Grade.Sendable) (Mode.captures st.ctx sc e)

let rule_of (c : Mode.capture) = match c.grade with Local (r, _) -> Grade.rule_name r | Sendable -> ""

let dedupe_caps cs =
  List.fold_left (fun acc (c : Mode.capture) -> if List.exists (fun (d : Mode.capture) -> d.name = c.name && d.binder = c.binder) acc then acc else acc @ [ c ]) [] cs

let and_list = function
  | [] -> ""
  | [ x ] -> x
  | l -> String.concat ", " (take (List.length l - 1) l) ^ " and " ^ List.nth l (List.length l - 1)

let what_caps cs =
  and_list (List.map (fun (c : Mode.capture) -> c.name ^ " : " ^ c.ty) cs) ^ if List.length cs = 1 then ", which is local" else ", which are local"

let env_of sc = List.map (fun (n, t) -> (n, Ty.to_string t, None, None, None)) (Mode.locals sc)

let secondaries cs =
  List.filter_map
    (fun (c : Mode.capture) ->
      Option.map (fun (s, p) -> (s, p, c.name ^ " bound here with grade local (" ^ rule_of c ^ ")")) c.binder)
    cs

(* the let initialiser of a capture's binder [(x init)], when it has one *)
let init_of st (c : Mode.capture) =
  match c.binder with Some (_, p) when p <> [] -> Hashtbl.find_opt st.inits (parent p @ [ 1 ]) | _ -> None

let is_eio (c : Mode.capture) =
  let pre s = String.length s >= 4 && String.sub s 0 4 = "Eio." in
  pre c.ty || pre c.name || String.length c.ty > 5 && String.sub c.ty 0 5 = "(Eio."

(* the structural hint by captured type; [place], the closure's, tells a lock
   body from a pool body *)
let structural_hint ?place st sc (cs : Mode.capture list) =
  match List.find_opt is_eio cs with
  | Some _ -> (
      match place with
      | Some { owner = ("Mutex.with_lock" | "Mutex.swap_lock") as l; _ } ->
          hint ~cls:Structural (Printf.sprintf "do IO outside `%s`; the lock body is sendable" l)
      | Some { owner = "Eio.Flight.make"; _ } ->
          hint ~cls:Structural "compute the weight from the value alone: it runs inside the flight's guard, with no IO"
      | _ -> hint ~cls:Structural "do IO before and after Par.with_pool")
  | None -> (
      match cs with
      | [] -> hint ~cls:Structural "share it behind a mutex: (Mutex.new (lambda ((u : unit)) INIT)) and Mutex.with_lock"
      | c :: _ ->
          let init = init_of st c in
          let ref_init = match init with Some { e = Ref x; _ } -> show st sc x | _ -> None in
          let is_ref = String.length c.ty > 5 && String.sub c.ty 0 5 = "(ref " in
          let init_text = Option.value ~default:"INIT" in
          if c.ty = "(ref int)" then
            hint ~cls:Structural
              (Printf.sprintf "use an atomic: (Atomic.make %s), (Atomic.incr %s), (Atomic.get %s)" (init_text ref_init) c.name c.name)
          else if is_ref then
            hint ~cls:Structural (Printf.sprintf "(Atomic.make %s), (Atomic.set %s v), (Atomic.get %s)" (init_text ref_init) c.name c.name)
          else
            hint ~cls:Structural
              (Printf.sprintf "share it behind a mutex: (Mutex.new (lambda ((u : unit)) %s)) and Mutex.with_lock"
                 (init_text (Option.bind init (show st sc)))))

(* ---------- the flow check (06 §7.4 flow points) ---------- *)


let param_place fname = { into = "passed to " ^ fname; owner = fname; kind = "parameter" }
let result_place name = { into = "returned by " ^ name; owner = "the result of " ^ name; kind = "result" }
let val_place name = { into = "stored in val " ^ name; owner = "val " ^ name; kind = "val" }
let field_place f = { into = "stored in field " ^ f; owner = "field " ^ f; kind = "field" }
let annot_place = { into = "annotated here"; owner = "the annotation"; kind = "annotation" }
let branch_place n = { into = "returned by parallel branch " ^ n; owner = "parallel branch " ^ n; kind = "branch result" }
let cell_place = { into = "stored in this cell"; owner = "the cell"; kind = "cell" }
let inner pl kind = { pl with kind }
let returned pl = { into = "returned by the closure " ^ pl.into; owner = pl.owner; kind = "result" }

(* own targets: a literal in no other flow is a flow into its own (inferred) type *)
let own_place (e : expr) =
  let what = match e.e with Tuple _ -> "tuple" | List _ -> "list" | Ref _ -> "cell" | Ctor { ml; _ } -> ml | _ -> "record" in
  { into = "stored in this " ^ what; owner = "this " ^ what; kind = "component" }

let subst_keep = Mty.subst_keep

(* the bindings an argument gives at invariant positions of its parameter: a cell's contents are
   what the cell holds, so a write must meet them (not the instance type's plain arrows) *)
let inv_binds st (p : Mty.t) (v : Mty.t) =
  let variance = Mode.variance st.ctx in
  let rec go under acc p v =
    match (p, v) with
    | Mty.Var (id, _), _ -> if under && not (List.mem_assoc id acc) then acc @ [ (id, v) ] else acc
    | Mty.Con (q, xs), Mty.Con (q', ys) when q = q' && List.length xs = List.length ys ->
        let vs = variance q in
        let inv i = q.name <> "$row" && match List.nth_opt vs i with Some Variance.Co -> false | _ -> true in
        let rec args i acc xs ys = match (xs, ys) with x :: xs, y :: ys -> args (i + 1) (go (under || inv i) acc x y) xs ys | _ -> acc in
        args 0 acc xs ys
    | Tuple xs, Tuple ys when List.length xs = List.length ys -> List.fold_left2 (go under) acc xs ys
    | Arrow (_, ps, r), Arrow (_, ps', r') when List.length ps = List.length ps' -> go under (List.fold_left2 (go under) acc ps ps') r r'
    | _ -> acc
  in
  go false [] p v

(* [p] has a type variable under an invariant constructor argument (only then do an argument's
   bindings matter, [inv_binds]) *)
let has_inv_var st (p : Mty.t) =
  let variance = Mode.variance st.ctx in
  let rec go under = function
    | Mty.Var _ -> under
    | Con (q, xs) ->
        let vs = variance q in
        List.exists (fun x -> x) (List.mapi (fun i x -> go (under || (q.name <> "$row" && match List.nth_opt vs i with Some Variance.Co -> false | _ -> true)) x) xs)
    | Tuple xs -> List.exists (go under) xs
    | Arrow (_, ps, r) -> List.exists (go under) (r :: ps)
  in
  go false p

let pushed_to st (e : expr) =
  match Hashtbl.find_opt st.pushed (e.loc, e.path) with
  | Some l -> List.find_map (fun (x, t, pl) -> if x == e then Some (t, pl) else None) l
  | None -> None

let push st (x : expr) t pl =
  let k = (x.loc, x.path) in
  let l = Option.value (Hashtbl.find_opt st.pushed k) ~default:[] in
  if not (List.exists (fun (y, _, _) -> y == x) l) then Hashtbl.replace st.pushed k ((x, t, pl) :: l)

let is_lost st (e : expr) = List.exists (fun x -> x == e) (Option.value (Hashtbl.find_opt st.lost (e.loc, e.path)) ~default:[])

let value_text st sc (e : expr) = match show st sc e with Some s -> s | None -> "this value"

(* A value text cut to [n] bytes at a scalar boundary, with "…", so a headline stays within 160 bytes (10 §1). *)
let cut_text n s =
  if String.length s <= n then s
  else
    let k = ref (max 0 (n - 3)) in
    while !k > 0 && Char.code s.[!k] land 0xC0 = 0x80 do decr k done;
    String.sub s 0 !k ^ "\xe2\x80\xa6"

(* a demand would be lost: send/mode-mismatch, a headline that fits 160 bytes; the target in [expected],
   the value's moded type in [actual], the remedy as a hint fix (07 §15) *)
let mode_mismatch st sc (e : expr) (t : Mty.t) pl ~flag =
  let what = if flag then "type argument" else "argument" in
  let fixed = String.length (Printf.sprintf "``requires a sendable %s; this position would lose that requirement" what) + 1 in
  let vt = cut_text (160 - fixed) (value_text st sc e) in
  let fixes =
    if flag then [ hint ("give the " ^ pl.kind ^ "'s type variable `(sendable a)`, or apply it directly") ]
    else [ hint ("annotate the " ^ pl.kind ^ " `(sendable (-> ..))` or apply it directly") ]
  in
  emit st
    (Diag.make ~code:"send/mode-mismatch" ~span:e.loc ~path:e.path ~fixes ~expected:(Mty.to_string t)
       ~actual:(Mty.to_string (Mode.mty st.ctx sc e))
       (Printf.sprintf "`%s` requires a sendable %s; this position would lose that requirement" vt what))

(* the backquoted names of a chain message, in order *)
let quoted msg =
  let parts = String.split_on_char '`' msg in
  List.filteri (fun i _ -> i mod 2 = 1) (take (List.length parts - (if List.length parts mod 2 = 0 then 1 else 0)) parts)

(* [Mode.chain]'s message and one secondary per link *)
let chain_secondaries st path =
  let msg, sites = Mode.chain st.ctx path in
  let names = quoted msg in
  let sec =
    List.mapi
      (fun i (s, pa) ->
        let label =
          match (List.nth_opt names i, List.nth_opt names (i + 1)) with
          | Some x, Some y -> "`" ^ x ^ "` mentions `" ^ y ^ "` here"
          | _ -> "mentioned here"
        in
        (s, pa, label))
      sites
  in
  (msg, sec)

let local_arrow st sc ~(place : place) (p : Mty.t) (a : expr) (v : Mty.t) ~nested =
  let owner = place.owner in
  let generic = Printf.sprintf "this function value is local, but %s requires (sendable (-> ...)) here" owner in
  let msg, secondary, fixes =
    match Mode.denot st.ctx sc a with
    | _ when nested && top_of v = None ->
        ( Printf.sprintf "%s holds a local function value, but %s requires %s" (value_text st sc a) owner (Mty.to_string p),
          [],
          [] )
    | DTop path ->
        let msg, sec = chain_secondaries st path in
        (msg, sec, [])
    | DLocal { name; param = true; binder } ->
        ( Printf.sprintf "`%s` is a parameter of plain arrow type %s, which is local; %s requires (sendable (-> ...))" name
            (Ty.to_string a.ty) owner,
          [],
          Option.to_list (param_fix st a binder) )
    | DLocal { name; _ } -> (Printf.sprintf "`%s` is a local function value; %s requires (sendable (-> ...))" name owner, [], [])
    | DNli { qname; _ } ->
        ( Printf.sprintf "`%s` is local (an Eio, (effect ambient) or unaudited interop item); %s requires (sendable (-> ...))"
            (String.concat "." qname) owner,
          [],
          [] )
    | DOther -> (
        match a.e with
        | App (_, xs) -> (
            match List.find_opt (fun (x : expr) -> grade st sc (Mode.mty st.ctx sc x) <> Grade.Sendable) xs with
            | Some x ->
                ( Printf.sprintf "this partial application is local: it captures %s : %s; %s requires (sendable (-> ...))"
                    (Option.value (name_of st sc x) ~default:"an argument") (Ty.to_string x.ty) owner,
                  [],
                  [] )
            | None -> (generic, [], []))
        | _ -> (generic, [], []))
  in
  emit st
    (Diag.make ~code:"send/local-arrow" ~span:a.loc ~path:a.path ~secondary ~fixes ~expected:(Mty.to_string p)
       ~actual:(Mty.to_string v) msg)

(* every local capture is graded G-Var and bound by a written parameter of the
   enclosing top-level fn: (sendable a) on each variable's written occurrence *)
let capture_var_fix st sc ~file ~at (cs : Mode.capture list) =
  let comp (c : Mode.capture) =
    match (c.grade, c.binder) with
    | Local (Grade.G_var, name), Some (_, bp) when bp <> [] -> (
        let pp = parent bp in
        match (enclosing_fn st bp, List.rev pp) with
        | Some fn, i :: (2 :: _ as rest) when List.rev (List.tl rest) = parent fn.body.path && i < List.length fn.params ->
            gvar_component st sc (Mty.plain (snd (List.nth fn.params i))) name
        | _ -> None)
    | _ -> None
  in
  let ms = List.map comp cs in
  if cs = [] || List.mem None ms then None else var_fix st ~file ~path:at (List.map Option.get ms)

(* a lambda literal at a sendable arrow: by its captures *)
let lambda_caps st sc ~(place : place) (lam : expr) =
  match dedupe_caps (local_caps st sc lam) with
  | [] -> ()
  | c0 :: _ as cs ->
      let all = local_caps st sc lam in
      let reason = "captured by the closure " ^ place.into in
      let s, p = c0.first in
      emit st
        (Diag.make ~code:"send/unsendable-capture" ~span:s ~path:p ~secondary:(secondaries cs)
           ~expected:"closure of mode sendable" ~actual:"closure of mode local" ~env:(env_of sc)
           ~unsafe_sites:(List.map (fun (c : Mode.capture) -> (fst c.first, snd c.first, c.ty, reason)) all)
           ~fixes:(Option.to_list (capture_var_fix st sc ~file:s.file ~at:p cs) @ [ structural_hint ~place st sc cs ])
           ~see:[ "send/not-sendable-type" ]
           (Printf.sprintf "the closure %s captures %s" place.into (what_caps cs)))

(* The value side of a flow keeps a (sendable a) flag only on a variable a let binding generalises:
   Mode keeps flags through instantiation (Mty.subst_keep), but elsewhere the obligation is site 1's
   at the instance. At a let-generalised variable the binding's inferred scheme cannot carry
   (sendable a), so a target that lacks the flag fails [`Var] (send/mode-mismatch). *)
let keep_flags _st sc (_ : expr) (m : Mty.t) =
  let gen = Mode.let_rigid sc in
  let kept = ref false in
  let rec go = function
    | Mty.Var (j, fl) ->
        let fl = fl && List.mem j gen in
        if fl then kept := true;
        Mty.Var (j, fl)
    | Arrow (md, ps, r) -> Arrow (md, List.map go ps, go r)
    | Con (p, ts) -> Con (p, List.map go ts)
    | Tuple ts -> Tuple (List.map go ts)
  in
  let m = go m in
  (m, !kept)

(* the subterm at a failure path (equal shapes only; see Mty Failure paths) *)
let rec sub_at (m : Mty.t) = function
  | [] -> Some m
  | i :: rest -> (
      match m with
      | Mty.Arrow (_, ps, r) -> if i < List.length ps then sub_at (List.nth ps i) rest else if i = List.length ps then sub_at r rest else None
      | Con (_, ts) | Tuple ts -> ( match List.nth_opt ts i with Some x -> sub_at x rest | None -> None)
      | Var _ -> None)

(* the value [e] (moded type [v]) at the target [t] *)
let leaf st sc (e : expr) (v : Mty.t) (t : Mty.t) (pl : place) =
  let v, kept = keep_flags st sc e v in
  let settle () =
    let k = (e.loc, e.path) in
    Hashtbl.replace st.lost k (e :: Option.value (Hashtbl.find_opt st.lost k) ~default:[])
  in
  match Mty.sub ~variance:(Mode.variance st.ctx) v t with
  | None -> ()  (* a target carrying the flag: the holder's instances are site 1's *)
  | Some { kind = `Demand; _ } -> mode_mismatch st sc e t pl ~flag:false
  | Some { kind = `Mode; at } -> (
      match e.e with
      | Lambda (_ :: _, _) when at = [] -> lambda_caps st sc ~place:pl e
      | _ -> (
          match (sub_at v at, sub_at t at) with
          | Some (Mty.Arrow (Sendable, _, _)), Some (Mty.Arrow (Local, _, _)) ->
              (* the reverse direction of an invariant position: a cell the target describes as
                 holding local functions would let one be stored where this value promises sendable *)
              emit st
                (Diag.make ~code:"send/local-arrow" ~span:e.loc ~path:e.path ~expected:(Mty.to_string t) ~actual:(Mty.to_string v)
                   ~fixes:[ hint "write (sendable (-> ..)) in the target type, or build the value at that type" ]
                   (Printf.sprintf
                      "%s holds a sendable function value in a mutable or invariant position, but %s (%s) admits local ones there"
                      (value_text st sc e) pl.owner (Mty.to_string t)))
          | _ -> local_arrow st sc ~place:pl t e v ~nested:(at <> [])))
  | Some { kind = `Var; _ } when kept ->
      settle ();
      mode_mismatch st sc e t pl ~flag:true
  | Some { kind = `Var; _ } ->
      emit st
        (Diag.make ~code:"send/not-sendable-type" ~span:e.loc ~path:e.path ~expected:(Mty.to_string t)
           ~actual:(Mty.to_string v)
           (Printf.sprintf "%s requires a sendable type variable here, but %s does not carry (sendable ..)" pl.owner
              (value_text st sc e)))
  | Some { kind = `Inv | `Arity; _ } -> ()

let list_path : Ty.path = { modpath = []; name = "list" }
let ref_path : Ty.path = { modpath = []; name = "ref" }

(* the written field type of a record type at [args] *)
let field_target st (p : Ty.path) f args =
  match Mode.field_decl st.ctx p f with
  | Some (dps, fm) when List.length dps = List.length args -> Some (subst_keep (List.combine dps args) fm)
  | _ -> None

let fields_flow st (p : Ty.path) args fs =
  List.iter
    (fun (f, (x : expr)) ->
      match field_target st p f args with Some t -> push st x t (field_place f) | None -> push st x (Mty.plain x.ty) (field_place f))
    fs

(* [e] arrives at target [t]: control forms pass it to their results, literals to their components,
   a lambda at an arrow is checked by captures (sendable) and passes the result to its body; any
   other value is compared by [Mty.sub] *)
let arrive st sc (e : expr) (v : unit -> Mty.t) (t : Mty.t) (pl : place) =
  match (e.e, t) with
  | Unsafe _, _ -> ()  (* assumed, 07 §9 *)
  | If (_, a, b), _ -> push st a t pl; push st b t pl
  | Match (_, cls), _ -> List.iter (fun (cl : clause) -> push st cl.body t pl) cls
  | (Let (_, b) | LetQ { body = b; _ } | Letrec (_, b) | Parallel { body = b; _ } | RuntimeCheck (_, _, b)), _ -> push st b t pl
  | Do xs, _ -> ( match List.rev xs with x :: _ -> push st x t pl | [] -> ())
  | Lambda ((_ :: _ as ps), b), Mty.Arrow (m, tps, tr) ->
      if m = Sendable then lambda_caps st sc ~place:pl e;
      if List.length tps = List.length ps then push st b tr (returned pl)
      else
        (* an arity the lambda does not have: the rest by [Mty.sub], its own mode already checked *)
        let vm = v () in
        leaf st sc e (if m = Sendable then (match vm with Mty.Arrow (_, ps, r) -> Mty.Arrow (Sendable, ps, r) | x -> x) else vm) t pl
  | Tuple xs, Mty.Tuple ts when List.length xs = List.length ts -> List.iter2 (fun x t -> push st x t (inner pl "component")) xs ts
  | List xs, Mty.Con (q, [ t1 ]) when q = list_path -> List.iter (fun x -> push st x t1 (inner pl "element")) xs
  | Ref x, Mty.Con (q, [ t1 ]) when q = ref_path -> push st x t1 (inner pl "cell")
  | Ctor { ml; args; row_tag = false; _ }, Mty.Con (p, targs) -> (
      match Mode.ctor_decl st.ctx p ml with
      | Some (dps, ms) when List.length dps = List.length targs && List.length ms = List.length args ->
          let s = List.combine dps targs in
          List.iter2 (fun x m -> push st x (subst_keep s m) (inner pl "constructor argument")) args ms
      | _ -> leaf st sc e (v ()) t pl)
  | Ctor { args; row_tag = true; _ }, _ -> List.iter (fun (x : expr) -> push st x (Mty.plain x.ty) (inner pl "constructor argument")) args
  | Record (fs, _), Mty.Con (p, targs) -> fields_flow st p targs fs
  | Update (x, fs, _), Mty.Con (p, targs) ->
      push st x t pl;
      fields_flow st p targs fs
  | _ -> leaf st sc e (v ()) t pl

(* the flows [e] starts: call arguments, set!, parallel branches, own targets of literals *)
let origins st sc (e : expr) ~targeted =
  match e.e with
  | App (f, args) ->
      (* a supplied optional argument is [Some x] in the typed tree (the typer wraps [~l:x]), while
         the parameter's target is the label's inner type: [x] arrives there, so a lambda at a
         (sendable ..) optional parameter is checked by its captures *)
      let args =
        let rec unwrap ls (args : expr list) =
          match (ls, args) with
          | Ty.Optional _ :: ls, ({ e = Ctor { ml = "Some"; path = []; args = [ x ]; row_tag = false; _ }; _ } :: args) -> x :: unwrap ls args
          | _ :: ls, a :: args -> a :: unwrap ls args
          | [], args -> args
          | _, [] -> []
        in
        let rec labels t = match Ty.repr t with Ty.TArrow (l, _, r) -> l :: labels r | _ -> [] in
        unwrap (labels f.ty) args
      in
      let fname = callee st sc f in
      let scheme = Mode.scheme st.ctx sc f in
      let inv =
        match scheme with
        | Mty.Arrow (_, ps, _) ->
            List.concat
              (List.map2
                 (fun p (a : expr) -> if has_inv_var st p then inv_binds st p (Mode.mty st.ctx sc a) else [])
                 (take (List.length args) ps) (take (List.length ps) args))
        | _ -> []
      in
      let m = subst_keep (inv @ Mty.bind scheme (Mty.plain f.ty)) scheme in
      let rec go m (args : expr list) =
        match (m, args) with
        | Mty.Arrow (_, ps, r), _ :: _ ->
            let k = min (List.length ps) (List.length args) in
            List.iter2 (fun p a -> push st a p (param_place fname)) (take k ps) (take k args);
            if k = List.length ps then go r (drop k args)
        | _ -> List.iter (fun (a : expr) -> push st a (Mty.plain a.ty) (param_place fname)) args
      in
      go m args
  | Set (a, b) ->
      let t = match Mode.mty st.ctx sc a with Mty.Con (q, [ m ]) when q = ref_path -> m | _ -> Mty.plain b.ty in
      push st b t cell_place
  | SetField (a, f, b, _) ->
      let t =
        match Ty.repr a.ty with
        | TCon (p, _) -> (
            let args = match Mode.mty st.ctx sc a with Mty.Con (q, ms) when q = p -> ms | _ -> ( match Mty.plain a.ty with Mty.Con (_, ms) -> ms | _ -> []) in
            match field_target st p f args with Some t -> t | None -> Mty.plain b.ty)
        | _ -> Mty.plain b.ty
      in
      push st b t (field_place f)
  | Parallel { binds; _ } -> List.iter (fun (n, (x : expr)) -> push st x (Mty.plain x.ty) (branch_place (Mode.local_name st.ctx ~at:e.path n))) binds
  | (Tuple _ | List (_ :: _) | Ref _ | Ctor _ | Record _ | Update _) when not targeted ->
      arrive st sc e (fun () -> Mode.mty st.ctx sc e) (Mty.plain e.ty) (own_place e)
  | _ -> ()

(* ---------- site 4: written types are well-formed ---------- *)


(* [(atomic T)], [(domain_local T)], [(Par.promise T)] and [(sendable T)] with T local whatever its
   variables (closed: graded with every variable sendable) are send/not-sendable-type at the type *)
let site4 st ~inside ~(at : Loc.span * int list) ?(skip = fun _ -> false) (w : Ast.ty) (s : Sexp.t option) (t : Ty.t) =
  let expand = Mode.expand st.ctx inside in
  List.iter
    (fun ((w : Ast.ty), (s : Sexp.t option), (t : Ty.t)) ->
      let what =
        match (w, t) with
        | TName (_, _, [ w' ]), TCon (({ modpath = []; name = "atomic" | "domain_local" } as p), [ t' ])
        | TName (_, _, [ w' ]), TCon (({ modpath = [ "Par" ]; name = "promise" } as p), [ t' ]) ->
            Some (Ty.path_to_string p, Mty.of_written ~expand w' t')
        | TSendable _, _ -> Some ("(sendable ..)", Mty.of_written ~expand w t)
        | _ -> None
      in
      match what with
      | Some (_, m) when not (skip m) -> (
          (* a locally abstract constant is graded as the variable it stands for, which site 4 takes
             sendable as it does any variable (closed: every variable sendable) *)
          match Grade.of_mty st.genv ~inside ~rigid:[] (Mty.unabstract m) with
          | Grade.Sendable -> ()
          | Local (rule, comp) ->
              let span, path = match s with Some s -> (s.span, s.path) | None -> at in
              let inner = Mty.to_string m in
              let whole = match w with TSendable _ -> "(sendable " ^ inner ^ ")" | _ -> Mty.to_string (Mty.of_written ~expand w t) in
              let key = (path, whole) in
              if not (Hashtbl.mem st.wf key) then (
                Hashtbl.replace st.wf key ();
                emit st
                  (Diag.make ~code:"send/not-sendable-type" ~span ~path ~expected:"a sendable type" ~actual:inner
                     ~fixes:[ hint "use a sendable type here, or a type variable" ]
                     (Printf.sprintf "`%s` is not well-formed: %s must be sendable, but %s (%s)" whole inner
                        (if comp = inner then "it is local" else comp ^ " is local")
                        (Grade.rule_name rule)))))
      | _ -> ())
    (List.rev (written_nodes w s t []))

let node st path = Hashtbl.find_opt st.forms path
let last p = match List.rev p with x :: _ -> Some x | [] -> None

(* every written type of a declaration: fn parameters and results, vals, fields, constructor
   arguments, aliases, sig vals *)
let site4_tops st (f : file) =
  let tdef_ty mp (n : string) = List.find_opt (fun (d : typedef) -> d.dpath = { Ty.modpath = mp; name = n }) f.typedefs in
  let sig_items mp items =
    let local_types = List.filter_map (function SigType (n, _, _, _, _) -> Some n | _ -> None) items in
    let rec mentions = function
      | Mty.Con ({ modpath = []; name }, ts) -> List.mem name local_types || List.exists mentions ts
      | Con (_, ts) | Tuple ts -> List.exists mentions ts
      | Arrow (_, ps, r) -> List.exists mentions (r :: ps)
      | Var _ -> false
    in
    List.iter
      (function
        | SigVal (_, scheme, { wty; wsite = (span, path); _ }) when path <> [] ->
            site4 st ~inside:mp ~at:(span, path) ~skip:mentions wty (child (node st path) 3) scheme.body
        | _ -> ())
      items
  in
  let fn mp (fn : fn) =
    let fp = parent fn.body.path in
    let form = node st fp in
    let at = (fn.body.loc, fp) in
    if List.length fn.rparams = List.length fn.params then
      List.iteri (fun i (w, (_, t)) -> site4 st ~inside:mp ~at w (child (child (child form 2) i) 2) t) (List.combine fn.rparams fn.params);
    site4 st ~inside:mp ~at fn.rret (child form 4) fn.ret
  in
  let rec go mp tops =
    List.iter
      (function
        | TFn fs -> List.iter (fn mp) fs
        | TMeasure f -> fn mp f
        | TVal { rty; ty; body; _ } ->
            let vp = parent body.path in
            site4 st ~inside:mp ~at:(body.loc, vp) rty (child (node st vp) 3) ty
        | TType ds ->
            List.iter
              (fun (d : Ast.tydecl) ->
                let head = if d.tparams = [] then d.tname.ipath else parent d.tname.ipath in
                let dpath = match last head with Some i -> parent head @ [ i + 1 ] | None -> head in
                let dnode = node st dpath in
                let at = (d.tname.loc, d.tname.ipath) in
                match (d.tdef, tdef_ty mp d.tname.name) with
                | Record wfs, Some { ddef = `Record tfs; _ } ->
                    List.iter
                      (fun (x : Ast.field) ->
                        match List.find_opt (fun (n, _, _) -> n = x.fname.name) tfs with
                        | Some (_, t, _) ->
                            let fnode = node st (parent x.fname.ipath) in
                            site4 st ~inside:mp ~at:(x.fname.loc, x.fname.ipath) x.fty (child fnode (if x.fmutable then 3 else 2)) t
                        | None -> ())
                      wfs
                | Variant (wcs, _), Some { ddef = `Variant tcs; _ } ->
                    List.iteri
                      (fun j (c, ws) ->
                        match List.assoc_opt c tcs with
                        | Some ts when List.length ts = List.length ws ->
                            let cnode = child dnode (j + 1) in
                            List.iteri (fun k (w, t) -> site4 st ~inside:mp ~at w (child cnode (k + 1)) t) (List.combine ws ts)
                        | _ -> ())
                      wcs
                | Alias w, Some { ddef = `Alias t; _ } -> site4 st ~inside:mp ~at w dnode t
                | _ -> ())
              ds
        | TModule { name; sg; body; _ } ->
            go (mp @ [ name ]) body;
            Option.iter (sig_items (mp @ [ name ])) sg
        | TFunctor { name; sg; body; params; _ } ->
            go (mp @ [ name ]) body;
            Option.iter (sig_items (mp @ [ name ])) sg;
            List.iter (fun (_, _, items) -> sig_items (mp @ [ name ]) items) params
        | TSig { items; _ } -> sig_items mp items
        | _ -> ())
      tops
  in
  go [] f.tops;
  Option.iter (sig_items []) f.file_sig

(* ---------- site 3: parallel ---------- *)

let combine_fix st sc (par : expr) pool (branches : (string * expr) list) body (finding_names : string list) =
  let title = "return values from the branches and combine them in the body" in
  let shape (x : expr) =
    match x.e with
    | Set
        ( ({ e = Var { ml = v; _ }; _ } as tgt),
          { e = App ({ e = Var { ml = op; nli = Some _; _ }; _ }, [ { e = Deref { e = Var { ml = v'; _ }; _ }; _ }; ei ]); _ } )
      when v = v' && (op = "+" || op = "*") && not (match name_of st sc tgt with Some n -> mentions st sc n ei | None -> true) ->
        Some (v, name_of st sc tgt, op, ei)
    | _ -> None
  in
  let edit =
    match List.map (fun (n, x) -> (n, shape x)) branches with
    | (_, Some (v, Some vn, op, _)) :: _ as shapes
      when List.for_all (function _, Some (v2, _, op2, _) -> v2 = v && op2 = op | _, None -> false) shapes
           && List.mem vn finding_names
           && (match body.e with Deref { e = Var { ml; _ }; _ } -> ml = v | _ -> false) -> (
        let texts = List.map (function n, Some (_, _, _, ei) -> Option.map (fun t -> (n, t)) (show st sc ei) | _, None -> None) shapes in
        match (show st sc pool, List.for_all Option.is_some texts) with
        | Some pt, true ->
            let texts = List.map Option.get texts in
            Some
              ("(parallel " ^ pt ^ " "
              ^ String.concat " " (List.map (fun (n, t) -> "(" ^ n ^ " " ^ t ^ ")") texts)
              ^ " (" ^ op ^ " " ^ String.concat " " (List.map fst texts) ^ "))")
        | _ -> None)
    | _ -> None
  in
  match edit with Some r -> maybe ~at:par title r | None -> hint title

let site3 st sc (par : expr) pool binds body =
  let named = List.map (fun (n, x) -> (Mode.local_name st.ctx ~at:par.path n, x)) binds in
  let offending = List.filter_map (fun (n, x) -> match local_caps st sc x with [] -> None | cs -> Some (n, cs)) named in
  (match offending with
  | [] -> ()
  | (_, c0 :: _) :: _ ->
      let cs = dedupe_caps (List.concat_map snd offending) in
      let bnames = List.map fst offending in
      let s, p = c0.first in
      let msg =
        Printf.sprintf "parallel %s %s %s %s"
          (if List.length bnames = 1 then "branch" else "branches")
          (and_list bnames)
          (if List.length bnames = 1 then "captures" else "capture")
          (what_caps cs)
      in
      emit st
        (Diag.make ~code:"send/unsendable-capture" ~span:s ~path:p ~secondary:(secondaries cs)
           ~expected:"branch closure of mode sendable" ~actual:"branch closure of mode local" ~env:(env_of sc)
           ~unsafe_sites:
             (List.concat_map
                (fun (n, cs) -> List.map (fun (c : Mode.capture) -> (fst c.first, snd c.first, c.ty, "captured by branch " ^ n)) cs)
                offending)
           ~fixes:[ combine_fix st sc par pool named body (List.map (fun (c : Mode.capture) -> c.name) cs); structural_hint st sc cs ]
           ~see:[ "send/not-sendable-type" ] msg)
  | (_, []) :: _ -> ());
  List.iter
    (fun (n, (x : expr)) ->
      let m = Mode.mty st.ctx sc x in
      match grade st sc m with
      | Grade.Sendable -> ()
      | Local (rule, comp) ->
          let ty = Mty.to_string m in
          emit st
            (Diag.make ~code:"send/not-sendable-type" ~span:x.loc ~path:x.path ~expected:"a sendable branch result" ~actual:ty
               (Printf.sprintf "parallel branch %s returns %s, %s (%s); a branch result crosses domains" n ty (local_component m comp)
                  (Grade.rule_name rule))))
    named

(* ---------- site 6: module boundaries (07 §2.3, §5; send/sig-grade) ---------- *)

let rec is_prefix pre l = match (pre, l) with [], _ -> true | x :: p, y :: l -> x = y && is_prefix p l | _ -> false

(* the written declarations of the file by path, and the node of a declaration's form *)
let written_decls (f : file) =
  let t = Hashtbl.create 16 in
  let rec go mp tops =
    List.iter
      (function
        | TType ds -> List.iter (fun (d : Ast.tydecl) -> Hashtbl.replace t { Ty.modpath = mp; name = d.tname.name } d) ds
        | TModule { name; body; _ } | TFunctor { name; body; _ } -> go (mp @ [ name ]) body
        | _ -> ())
      tops
  in
  go [] f.tops;
  t

let decl_node st (d : Ast.tydecl) =
  let head = if d.tparams = [] then d.tname.ipath else parent d.tname.ipath in
  let dpath = match last head with Some i -> parent head @ [ i + 1 ] | None -> head in
  node st dpath

(* the field or constructor that makes a declaration local, with its rule and where it is written:
   a mutable field first, then the first component whose grade is local, preferring one that does
   not mention a type of the file (whose grade may be local only through this one, coinductively) *)
let culprit st (f : file) (written : (Ty.path, Ast.tydecl) Hashtbl.t) ~inside (p : Ty.path) =
  match List.find_opt (fun (td : typedef) -> td.dpath = p) f.typedefs with
  | None -> None
  | Some td -> (
      let wd = Hashtbl.find_opt written p in
      let at_decl = Option.map (fun (d : Ast.tydecl) -> (d.tname.loc, d.tname.ipath)) wd in
      let user =
        let paths = List.map (fun (td : typedef) -> td.dpath) f.typedefs in
        let rec go = function
          | Mty.Con (q, ts) -> List.mem q paths || List.exists go ts
          | Tuple ts -> List.exists go ts
          | Arrow (_, ps, r) -> List.exists go (r :: ps)
          | Var _ -> false
        in
        go
      in
      let pick (items : (string * Mty.t * (Loc.span * int list) option) list) =
        let local (what, m, at) =
          match Grade.of_mty st.genv ~inside ~rigid:[] m with
          | Grade.Local (r, comp) -> Some (Printf.sprintf "%s holds %s, which is local" what comp, r, at)
          | Sendable -> None
        in
        match List.find_map local (List.filter (fun (_, m, _) -> not (user m)) items) with
        | Some x -> Some x
        | None -> List.find_map local items
      in
      match td.ddef with
      | `Record fs -> (
          let wfield n =
            match wd with
            | Some { tdef = Record wfs; _ } -> List.find_opt (fun (x : Ast.field) -> x.fname.name = n) wfs
            | _ -> None
          in
          let at n = match wfield n with Some x -> Some (x.fname.loc, x.fname.ipath) | None -> at_decl in
          match List.find_opt (fun (_, _, m) -> m) fs with
          | Some (n, _, _) -> Some (Printf.sprintf "field `%s` is mutable" n, Grade.G_mut, at n)
          | None ->
              pick
                (List.map
                   (fun (n, t, _) ->
                     let m = match Mode.field_decl st.ctx p n with Some (_, m) -> m | None -> Mty.plain t in
                     ("field `" ^ n ^ "`", m, at n))
                   fs))
      | `Variant cs ->
          let dnode = Option.bind wd (decl_node st) in
          let cat c =
            match wd with
            | Some { tdef = Variant (wcs, _); _ } -> (
                match List.find_index (fun (c', _) -> c' = c) wcs with
                | Some j -> ( match child dnode (j + 1) with Some s -> Some (s.span, s.path) | None -> at_decl)
                | None -> at_decl)
            | _ -> at_decl
          in
          pick
            (List.concat_map
               (fun (c, ts) ->
                 let ms =
                   match Mode.ctor_decl st.ctx p c with
                   | Some (_, ms) when List.length ms = List.length ts -> ms
                   | _ -> List.map Mty.plain ts
                 in
                 List.map (fun m -> ("constructor `" ^ c ^ "`", m, cat c)) ms)
               cs)
      | `Alias t -> (
          match Grade.of_mty st.genv ~inside ~rigid:[] (Mty.plain t) with
          | Grade.Local (Grade.G_sig, comp) ->
              Some (Printf.sprintf "its definition is %s, which a signature makes abstract without sendable" comp, Grade.G_sig, at_decl)
          | Local (r, comp) when comp = Ty.to_string t -> Some ("its definition " ^ comp ^ " is local", r, at_decl)
          | Local (r, comp) -> Some (Printf.sprintf "its definition %s holds %s, which is local" (Ty.to_string t) comp, r, at_decl)
          | Sendable -> None)
      | `Gadt cs ->
          let dnode = Option.bind wd (decl_node st) in
          let cat c =
            match wd with
            | Some { tdef = Gadt gs; _ } -> (
                match List.find_index (fun (g : Ast.gctor) -> g.gname.name = c) gs with
                | Some j -> ( match child dnode (j + 1) with Some s -> Some (s.span, s.path) | None -> at_decl)
                | None -> at_decl)
            | _ -> at_decl
          in
          pick
            (List.concat_map
               (fun (c, _, ts, _) ->
                 let ms =
                   match Mode.ctor_decl st.ctx p c with
                   | Some (_, ms) when List.length ms = List.length ts -> ms
                   | _ -> List.map Mty.plain ts
                 in
                 List.map (fun m -> ("constructor `" ^ c ^ "`", m, cat c)) ms)
               cs)
      | `Abstract -> None)

let sig_type_fix = hint "change the representation (no mutable field or local component), or drop sendable from the declaration"
let sig_val_fix = hint "make the implementation sendable, or weaken the declaration"

(* 07 §2.3: each [(type t sendable)] of [items] against the grade of [path_of t] seen from [inside];
   [report shown what rule at] emits ([shown]: the declaration as written, "(box a)") *)
let sig_types st f written ~inside ~(path_of : string -> Ty.path) items ~report =
  List.iter
    (function
      | SigType (n, _, _, { tsendable = true; _ }, ps) -> (
          let p = path_of n in
          let shown = match ps with [] -> n | _ -> "(" ^ String.concat " " (n :: ps) ^ ")" in
          if List.exists (fun (td : typedef) -> td.dpath = p) f.typedefs then
            match Grade.tsig st.genv ~inside p with
            | Flows _ -> ()
            | Tlocal G_sig when Grade.tsig st.genv ~inside:p.modpath p <> Tlocal G_sig ->
                (* sealed by the module's own signature (the body's grade differs): a client's view *)
                report shown "it is abstract in its own signature, which does not declare it sendable" Grade.G_sig None
            | Tlocal r -> (
                match culprit st f written ~inside:p.modpath p with
                | Some (what, r, at) -> report shown what r at
                | None -> report shown "its grade is local" r None))
      | _ -> ())
    items

(* 07 §5: a sig val's implementation Mty against its declared Mty: modes (a plain sig arrow is
   local, so anything conforms) and (sendable a) on the implementation but not the declaration *)
let sig_val st ~(local : unit -> string * (Loc.span * int list * string) list) ~def ~(impl : Mty.t) ~(decl : Mty.t) =
  let variance = Mode.variance st.ctx in
  let decl_rigid = List.filter_map (fun (id, fl) -> if fl then None else Some id) (var_ids [] decl) in
  let flags =
    List.find_map
      (fun id ->
        match List.assoc_opt id (Mty.bind impl decl) with
        | Some (Mty.Var (_, false)) -> Some (Printf.sprintf "the implementation requires `%s` sendable, which the declaration does not" (var_name impl id))
        | Some (Mty.Var (_, true)) | None -> None
        | Some m -> (
            match Grade.of_mty st.genv ~inside:(parent def) ~rigid:decl_rigid m with
            | Grade.Sendable -> None
            | Local (r, comp) ->
                Some
                  (Printf.sprintf "the implementation requires `%s` sendable, but the declaration instantiates it with %s, %s (%s)"
                     (var_name impl id) (Mty.to_string m) (local_component m comp) (Grade.rule_name r))))
      (flagged impl)
  in
  match flags with
  | Some msg -> Some (msg, [])
  | None -> (
      match Mty.sub ~variance impl decl with
      | None -> None
      | Some { at = []; kind = `Mode } -> Some (local ())
      | Some { kind = `Var; _ } -> Some ("the implementation requires a type variable sendable, which the declaration does not", [])
      | Some { kind = `Demand; _ } ->
          Some ("the implementation demands a sendable argument, which the declaration does not", [])
      | Some _ -> Some (Printf.sprintf "the implementation is %s, which exceeds it" (Mty.to_string impl), []))

(* where an argument module's value [n] gets its moded type at a functor application *)
type arg_view =
  | Declared of { owner : string; mty : Mty.t; site : Loc.span * int list }  (* a signature's declaration *)
  | Impl of string list * Mty.t  (* an implementation, by def path *)
  | Hidden  (* not in the argument's signature: a type error elsewhere *)
  | Unknown  (* nothing to check it against *)

type arg_module =
  | Direct of sig_item list option  (* a (module A ..), its own signature *)
  | Applied of (string list * sig_item list option) option
      (* a (module N (F A)): F's path and result signature, when F is found *)

let rec requires = function
  | Mty.Arrow (Sendable, _, _) | Var (_, true) -> true
  | Arrow (_, ps, r) -> List.exists requires (r :: ps)
  | Con (_, ts) | Tuple ts -> List.exists requires ts
  | Var _ -> false

let site6 st (f : file) =
  let written = written_decls f in
  let modules : (string list, arg_module) Hashtbl.t = Hashtbl.create 8 in
  let functors = Hashtbl.create 4 in
  let emit_sig ~span ~path ?(secondary = []) ~fixes ?expected ?actual msg =
    emit st (Diag.make ~code:"send/sig-grade" ~span ~path ~secondary ~fixes ?expected ?actual msg)
  in
  (* a module's own signature, checked against its body *)
  let own mp items ~(site : Loc.span * int list) =
    sig_types st f written ~inside:mp ~path_of:(fun n -> { Ty.modpath = mp; name = n }) items ~report:(fun n what r at ->
        let span, path = Option.value at ~default:site in
        emit_sig ~span ~path ~fixes:[ sig_type_fix ] ~expected:"sendable" ~actual:"local"
          (Printf.sprintf "`%s` is declared sendable in the signature, but %s (%s)" n what (Grade.rule_name r)));
    List.iter
      (function
        | SigVal (n, scheme, { wty; wsite = (span, path); _ }) when path <> [] -> (
            let def = mp @ [ n ] in
            match Mode.impl_mty st.ctx def with
            | None -> ()
            | Some impl -> (
                let decl = Mode.sig_mty st.ctx ~inside:mp ~into:mp items wty scheme in
                match sig_val st ~local:(fun () -> chain_secondaries st def) ~def ~impl ~decl with
                | None -> ()
                | Some (why, secondary) ->
                    emit_sig ~span ~path ~secondary ~fixes:[ sig_val_fix ] ~expected:(Mty.to_string decl) ~actual:(Mty.to_string impl)
                      (Printf.sprintf "the signature declares `%s : %s`, but %s" n (Mty.to_string decl) why)))
        | _ -> ())
      items
  in
  (* an innermost-outward lookup from [mp] *)
  let rec resolve tbl mp q = match Hashtbl.find_opt tbl (mp @ q) with Some x -> Some (mp @ q, x) | None -> ( match List.rev mp with [] -> None | _ :: r -> resolve tbl (List.rev r) q) in
  let sig_val_of items n =
    List.find_map (function SigVal (n', scheme, w) when n' = n -> Some (scheme, w) | _ -> None) items
  in
  (* The argument's value [n] as the functor body will see it. The body trusts its parameter's
     declarations (Mode: a parameter's sig val has its declared Mty, its types their declared grade),
     so EVERY argument must be checked here, an applied functor included: declared against declared
     (F's result signature, a plain arrow local), else F's body implementation, else unknown and
     reported. Treating parameter values as local would leave an applied functor's argument values
     unchecked. *)
  let view aq aname n =
    match Hashtbl.find_opt modules aq with
    | Some (Direct (Some items)) -> (
        match sig_val_of items n with
        | Some (scheme, { wty; wsite; _ }) ->
            Declared { owner = aname ^ "'s signature"; mty = Mode.sig_mty st.ctx ~inside:aq ~into:aq items wty scheme; site = wsite }
        | None -> Hidden)
    | Some (Direct None) -> ( match Mode.impl_mty st.ctx (aq @ [ n ]) with Some m -> Impl (aq @ [ n ], m) | None -> Hidden)
    | Some (Applied (Some (fq, Some items))) -> (
        match sig_val_of items n with
        | Some (scheme, { wty; wsite; _ }) ->
            Declared
              { owner = String.concat "." fq ^ "'s result signature"; mty = Mode.sig_mty st.ctx ~inside:fq ~into:aq items wty scheme; site = wsite }
        | None -> Hidden)
    | Some (Applied (Some (fq, None))) -> ( match Mode.impl_mty st.ctx (fq @ [ n ]) with Some m -> Impl (fq @ [ n ], m) | None -> Unknown)
    | Some (Applied None) | None -> Unknown
  in
  (* a functor application: the argument's client view against the parameter's signature *)
  let app mp ~site ~fpath ~apath =
    match (resolve functors mp fpath, resolve modules mp apath) with
    | Some (fq, ([ (x, _, items) ], _)), Some (aq, _) ->
        let fname = String.concat "." fq and aname = String.concat "." aq in
        let span, path = site in
        sig_types st f written ~inside:mp ~path_of:(fun n -> { Ty.modpath = aq; name = n }) items ~report:(fun n what r at ->
            let secondary = match at with Some (s, p) when (s, p) <> site -> [ (s, p, "the local component") ] | _ -> [] in
            emit_sig ~span ~path ~secondary ~fixes:[ sig_type_fix ] ~expected:"sendable" ~actual:"local"
              (Printf.sprintf "%s's parameter %s declares `%s` sendable, but in %s, %s (%s)" fname x n aname what (Grade.rule_name r)));
        let unknown = ref false in
        List.iter
          (function
            | SigVal (n, scheme, { wty; _ }) -> (
                let decl = Mode.sig_mty st.ctx ~inside:fq ~into:aq items wty scheme in
                let report impl why secondary =
                  emit_sig ~span ~path ~secondary ~fixes:[ sig_val_fix ] ~expected:(Mty.to_string decl) ~actual:(Mty.to_string impl)
                    (Printf.sprintf "%s's parameter %s declares `%s : %s`, but %s" fname x n (Mty.to_string decl) why)
                in
                match view aq aname n with
                | Hidden -> ()
                | Unknown ->
                    if requires decl && not !unknown then (
                      unknown := true;
                      emit_sig ~span ~path ~fixes:[ hint "apply the functor to a module defined in this file" ]
                        (Printf.sprintf "%s's parameter %s declares `%s : %s`, but the argument's signature is unknown" fname x n
                           (Mty.to_string decl)))
                | Impl (def, impl) -> (
                    match sig_val st ~local:(fun () -> chain_secondaries st def) ~def ~impl ~decl with
                    | None -> ()
                    | Some (why, secondary) -> report impl ("for " ^ aname ^ ", " ^ why) secondary)
                | Declared { owner; mty; site = (s, p) } -> (
                    let local () =
                      ( Printf.sprintf "%s declares `%s : %s`, a plain arrow, which is local" owner n (Mty.to_string mty),
                        [ (s, p, "declared here") ] )
                    in
                    match sig_val st ~local ~def:(aq @ [ n ]) ~impl:mty ~decl with
                    | None -> ()
                    | Some (why, secondary) ->
                        let why = if secondary = [] then Printf.sprintf "%s declares `%s : %s`: %s" owner n (Mty.to_string mty) why else why in
                        report mty why secondary))
            | _ -> ())
          items;
        ()
    | _ -> ()
  in
  let rec go mp tops =
    List.iter
      (function
        | TModule { name; sg; body; site; _ } ->
            let m = mp @ [ name ] in
            go m body;
            Hashtbl.replace modules m (Direct sg);
            Option.iter (own m ~site) sg
        | TFunctor { name; sg; body; params; site; _ } ->
            let m = mp @ [ name ] in
            go m body;
            Hashtbl.replace functors m (params, sg);
            Option.iter (own m ~site) sg
        | TModuleApp { name; functor_ = fp, fname; arg = ap, an; site; _ } ->
            app mp ~site ~fpath:(fp @ [ fname ]) ~apath:(ap @ [ an ]);
            Hashtbl.replace modules (mp @ [ name ])
              (Applied (Option.map (fun (fq, (_, sg)) -> (fq, sg)) (resolve functors mp (fp @ [ fname ]))))
        | _ -> ())
      tops
  in
  go [] f.tops;
  match (f.file_sig, f.sig_site) with Some items, Some site -> own [] items ~site | Some items, None -> own [] items ~site:(Loc.dummy, []) | None, _ -> ()

(* ---------- send/forbidden-import: an imported item inside Domain, Thread, .. (07 §6) ---------- *)
(* ---------- send/missing-audit: a user .nli item mentioning a checked constructor (07 §11 gap 2) ---------- *)

(* the checked constructors: their well-formedness (07 G-Atomic, G-Mutex, G-DLocal, the promise)
   is enforced only because their prelude constructors carry (sendable a); a user .nli item that
   mentions one could build or return one with local contents *)
let checked_ctor (mp, n) =
  match (mp, n) with [], ("atomic" | "mutex" | "domain_local") | [ "Par" ], "promise" -> true | _ -> false

let ctor_text (mp, n) = String.concat "." (mp @ [ n ])

(* the first checked constructor a written type mentions, anywhere *)
let rec ty_mentions (t : Ast.ty) =
  let first f l = List.find_map f l in
  match t with
  | TName (mp, n, _) when checked_ctor (mp, n) -> Some (ctor_text (mp, n))
  | TName (_, _, ts) | TTuple ts -> first ty_mentions ts
  | TVar _ -> None
  | TArrow (ps, r) -> ( match first (fun (_, t) -> ty_mentions t) ps with Some c -> Some c | None -> ty_mentions r)
  | TRefine (_, t, _) | TSendable t -> ty_mentions t
  | TResult (t, RowType e) -> first ty_mentions [ t; e ]
  | TResult (t, Row tags) -> first ty_mentions (t :: List.concat_map snd tags)

let tydef_mentions (d : Ast.tydef) =
  match d with
  | Variant (cs, _) -> List.find_map ty_mentions (List.concat_map snd cs)
  | Record fs -> List.find_map (fun (f : Ast.field) -> ty_mentions f.fty) fs
  | Alias t -> ty_mentions t
  | Gadt gs ->
      List.find_map
        (fun (g : Ast.gctor) -> List.find_map ty_mentions (List.map snd g.gargs @ [ g.gresult ]))
        gs

let missing_audit ~span ~path name ctor =
  Diag.make ~code:"send/missing-audit" ~span ~path
    ~fixes:[ hint "add sendable (audit \"reason\") after the item's other attributes, saying why the contents are sendable" ]
    (Printf.sprintf
       "`%s` mentions `%s` (a checked constructor); an imported item that builds or returns one must carry `sendable (audit \"…\")`"
       name ctor)

(* the module paths the file opens, module bodies included (each is emitted as [open P], Emit TOpen) *)
let rec open_paths (tops : top list) =
  List.concat_map (function TOpen (p, _) -> [ p ] | TModule { body; _ } | TFunctor { body; _ } -> open_paths body | _ -> []) tops

(* every item of every user .nli ([f.imports]; the prelude is loaded by Env, never imported): a
   forbidden OCaml path first, else a checked constructor without the audit; one diagnostic per item *)
let forbidden_items st (f : file) =
  let opens = List.sort_uniq compare (open_paths f.tops) in
  List.iter
    (fun (i : import) ->
      List.iter
        (fun (it : Nli.item) ->
          let modpath = String.split_on_char '.' i.imodule in
          (* a val is checked in the path it is emitted as (a dotless shim under the import's path); a type
             shim is pasted as written *)
          let name, ml, attrs, span, path, mentions =
            match it with
            | NVal { name; attrs; span; path; ty } -> (name, Env.nli_checked_ml_name ~modpath name attrs, attrs, span, path, ty_mentions ty)
            | NType { name; attrs; span; path; def; _ } -> (name, Env.nli_ml_name ~modpath name attrs, attrs, span, path, Option.bind def tydef_mentions)
          in
          (* a module-relative shim path is also read under the import and under every open (Emit prints it as
             written after [open P]); a dotless val shim, printed bare after [open P], under every open too *)
          let readings =
            match List.find_map (function Nli.Shim p -> Some (String.trim p) | _ -> None) attrs with
            | None -> []
            | Some p ->
                let dotless =
                  match it with
                  | NVal { name; _ } when p <> "" && not (String.contains p '.') ->
                      (* A dotted item keeps its submodule ([Sub.f] under (open O) is [O.Sub.p]) *)
                      let pre = fst (Env.split_dotted name) in
                      (* printed bare, a name the opened modules lack is Stdlib's ([input_value]) *)
                      (if pre = [] then [ p ] else []) @ List.map (fun o -> String.concat "." (o @ pre @ [ p ])) opens
                  | _ -> []
                in
                Nli.relative_readings ~prefixes:(List.sort_uniq compare (modpath :: opens)) p @ dotless
          in
          match List.find_opt Nli.forbidden_ocaml_path (ml :: readings) with
          | Some r -> emit st (Nli.forbidden_import ~span ~path (Nli.canonical_ocaml_path r))
          | None ->
            match mentions with
            | Some ctor when not (List.mem Nli.Sendable attrs) -> emit st (missing_audit ~span ~path name ctor)
            | _ -> ())
        i.iitems)
    f.imports

(* ---------- send/par-in-fiber (07 §7) ---------- *)

(* a parallel form or a Par call lexically inside a lambda written directly as an argument of an
   Eio.Fiber primitive or of Eio.Clock.with-timeout?; named functions are not followed *)
let par_in_fiber st (e : expr) what =
  let inside (l : expr) =
    is_prefix l.path e.path && l.loc.file = e.loc.file && l.loc.start.off <= e.loc.start.off && e.loc.stop.off <= l.loc.stop.off
  in
  match List.find_opt (fun (l, _) -> inside l) st.fibers with
  | Some (_, prim) when not (Hashtbl.mem st.fiber_seen (e.loc, e.path)) ->
      Hashtbl.replace st.fiber_seen (e.loc, e.path) ();
      emit st
        (Diag.make ~code:"send/par-in-fiber" ~span:e.loc ~path:e.path ~fixes:[ hint (Printf.sprintf "move it out of the fiber: run it before or after the %s call" prim) ]
           (Printf.sprintf "%s inside a fiber of %s blocks this domain's Eio scheduler until it finishes (07 §7)" what prim))
  | _ -> ()

let fiber_call st sc (e : expr) (f : expr) (args : expr list) =
  match Mode.denot st.ctx sc f with
  | DNli { qname = [ "Eio"; "Fiber"; ("both" | "fork" | "all" | "map") ] | [ "Eio"; "Clock"; "with-timeout?" ] as q; prelude = true } ->
      let prim = String.concat "." q in
      let is_lambda (x : expr) = match x.e with Lambda _ -> true | _ -> false in
      (* both, fork, map and Clock.with-timeout?: a lambda argument; all: a lambda inside its list literal *)
      let lambdas (a : expr) =
        match (q, a.e) with [ _; _; "all" ], List xs -> List.filter is_lambda xs | [ _; _; "all" ], _ -> [] | _ -> if is_lambda a then [ a ] else []
      in
      st.fibers <- List.map (fun l -> (l, prim)) (List.concat_map lambdas args) @ st.fibers
  | DNli { qname = "Par" :: rest; prelude = true } when (match rest with "Dls" :: _ -> false | _ -> true) ->
      par_in_fiber st e ("`" ^ String.concat "." ("Par" :: rest) ^ "`")
  | _ -> ()

(* ---------- send/par-in-lock ---------- *)

(* a Par task item referenced in a lock body, or a parallel form there (as par-in-fiber), once
   per node however many bodies reach it *)
let par_tasks = [ "spawn"; "join"; "map"; "for"; "reduce"; "with_pool" ]

let par_in_lock st (f : file) =
  let seen = Hashtbl.create 4 in
  List.iter
    (fun (b : Lock_walk.body) ->
      List.iter
        (fun (e : expr) ->
          let task = match (e.e, Mode.prelude_qname e) with Parallel _, _ -> true | _, Some [ "Par"; x ] -> List.mem x par_tasks | _ -> false in
          if task && not (Hashtbl.mem seen (e.loc, e.path)) then (
            Hashtbl.replace seen (e.loc, e.path) ();
            emit st
              (Diag.make ~code:"send/par-in-lock" ~span:e.loc ~path:e.path ~fixes:[ hint "start and join tasks outside the lock" ]
                 "a `Par` task inside a lock body deadlocks if the task takes the same mutex; start and join tasks outside the lock")))
        b.exprs)
    (Lock_walk.bodies f)

(* ---------- send/lock-order ---------- *)

(* a lock call on a levelled section's direct execution path ([run]) whose declared level is not
   strictly greater, once per (section, inner call) pair *)
let lock_order st (f : file) =
  let level = Lock_walk.levels f in
  let seen = Hashtbl.create 4 in
  List.iter
    (fun (b : Lock_walk.body) ->
      match level b.mutex with
      | None -> ()
      | Some lo ->
          List.iter
            (fun (x : expr) ->
              match x.e with
              | App (h, m :: _ :: _) when Lock_walk.is_lock h -> (
                  match level m with
                  | Some li when li <= lo && not (Hashtbl.mem seen (b.call.loc, x.loc, x.path)) ->
                      Hashtbl.replace seen (b.call.loc, x.loc, x.path) ();
                      emit st
                        (Diag.make ~code:"send/lock-order" ~span:x.loc ~path:x.path
                           ~fixes:[ hint "give the inner lock a higher level, or take one lock" ]
                           (Printf.sprintf "lock level %d taken inside a level %d section; nested locks must strictly increase their level" li lo))
                  | _ -> ())
              | _ -> ())
            b.run)
    (Lock_walk.bodies f)

(* ---------- send/lock-not-applied ---------- *)

let lock_not_applied st (f : file) =
  List.iter
    (fun (e : expr) ->
      emit st
        (Diag.make ~code:"send/lock-not-applied" ~span:e.loc ~path:e.path
           ~fixes:[ hint "apply `Mutex.with_lock m (lambda …)` at the use site" ]
           "`Mutex.with_lock` and `swap_lock` must be applied directly to the mutex and the body; an alias or partial application hides the lock section"))
    (Lock_walk.unapplied f)

(* ---------- the file ---------- *)

let visit st sc (e : expr) =
  (* the flow into [e]; an annotation (: e T) is a flow point of its own: [e] is checked against T,
     then assumed (Mode gives it T's Mty when T is (sendable ..)), so a flow into the annotated
     expression compares that Mty *)
  let incoming = pushed_to st e in
  (match Hashtbl.find_opt st.annots (e.loc, e.path) with
  | Some w ->
      let tnode = node st (parent e.path @ [ 2 ]) in
      site4 st ~inside:(Mode.inside sc) ~at:(e.loc, e.path) w tnode e.ty;
      let t = Mty.of_written ~expand:(Mode.expand st.ctx (Mode.inside sc)) w e.ty in
      let before = List.length st.out in
      arrive st sc e (fun () -> Mode.mty_unassumed st.ctx sc e) t annot_place;
      (* a failed annotation is reported once, not again by the flow into it *)
      if List.length st.out = before then Option.iter (fun (t', pl) -> leaf st sc e (Mode.mty st.ctx sc e) t' pl) incoming
  | None -> Option.iter (fun (t, pl) -> arrive st sc e (fun () -> Mode.mty st.ctx sc e) t pl) incoming);
  let targeted = incoming <> None || Hashtbl.mem st.annots (e.loc, e.path) in
  origins st sc e ~targeted;
  (* requirement sites 1 and 3 *)
  match e.e with
  | Let (bs, _) ->
      List.iter
        (fun (p, (x : expr)) ->
          Hashtbl.replace st.inits x.path x;
          (* [(let ((mk Atomic.make)) ..)]: the alias keeps the scheme (Mode), so the demand is checked
             where the alias is instantiated, not at this occurrence (whose variables the let
             generalises, rigid here) *)
          match (p, x.e) with PVar _, Var _ -> Hashtbl.replace st.heads (x.loc, x.path) () | _ -> ())
        bs
  | App (({ e = Var _ | Field _; _ } as f), args) ->
      Hashtbl.replace st.heads (f.loc, f.path) ();
      fiber_call st sc e f args;
      site1 st sc ~at:e f args
  | App (f, args) -> site1 st sc ~at:e f args
  | Var _ ->
      (* a flow settled this occurrence's flags at let-generalised variables (carried or reported) *)
      if not (Hashtbl.mem st.heads (e.loc, e.path) || is_lost st e) then site1 st sc ~at:e e []
  | Field (x, _, _, _) ->
      (* the field's instance is graded here (field_scheme), so the receiver's occurrence is not again *)
      (match (x.e, field_scheme st sc e) with Var _, Some s when flagged s <> [] -> Hashtbl.replace st.heads (x.loc, x.path) () | _ -> ());
      if not (Hashtbl.mem st.heads (e.loc, e.path)) then site1 st sc ~at:e e []
  | Parallel { pool; binds; body } ->
      par_in_fiber st e "parallel";
      site3 st sc e pool binds body
  | _ -> ()

(* the written result of every fn and the written type of every val: their bodies' targets *)
let roots st (f : file) =
  let rec go mp tops =
    let expand = Mode.expand st.ctx mp in
    List.iter
      (function
        | TFn fs -> List.iter (fun (fn : fn) -> push st fn.body (Mty.of_written ~expand fn.rret fn.ret) (result_place fn.name)) fs
        | TMeasure fn -> push st fn.body (Mty.of_written ~expand fn.rret fn.ret) (result_place fn.name)
        | TVal { name; ty; rty; body; _ } -> push st body (Mty.of_written ~expand rty ty) (val_place name)
        | TModule { name; body; _ } | TFunctor { name; body; _ } -> go (mp @ [ name ]) body
        | _ -> ())
      tops
  in
  go [] f.tops

(* ---------- unsafe_sendable sites, audited items ---------- *)

(* the root expressions of the file (fn, measure, val, test and property bodies and contracts,
   module and functor bodies included), in source order *)
let rec body_roots acc = function
  | TFn fs -> List.fold_left (fun acc (f : fn) -> List.rev_append (f.body :: List.map snd f.contracts) acc) acc fs
  | TMeasure f -> List.rev_append (f.body :: List.map snd f.contracts) acc
  | TVal { body; _ } | TTest (_, body) | TTestIo (_, body) -> body :: acc
  | TProperty p -> List.rev_append (List.map snd p.binds @ [ p.body ]) acc
  | TModule { body; _ } | TFunctor { body; _ } -> List.fold_left body_roots acc body
  | TPred _ | TQualifier _ | TInvariant _ | TType _ | TModuleApp _ | TSig _ | TOpen _ -> acc

let by_offset (a : Loc.span) (b : Loc.span) = compare (a.file, a.start.off, a.stop.off) (b.file, b.start.off, b.stop.off)

(* every [Unsafe] node with its reason, in source order *)
let unsafe_sites (f : file) =
  let acc = ref [] in
  List.iter
    (Infer.iter_expr (fun (e : expr) -> match e.e with Unsafe (_, r) -> acc := (e, r) :: !acc | _ -> ()))
    (List.rev (List.fold_left body_roots [] f.tops));
  List.stable_sort (fun ((a : expr), _) ((b : expr), _) -> by_offset a.loc b.loc) !acc

(* the [sendable (audit ..)] items of every imported user .nli, used or not; the prelude is not
   imported, so its pre-audited items never appear *)
let audited (f : file) =
  List.concat_map
    (fun (i : import) ->
      List.filter_map
        (fun (it : Nli.item) ->
          let attrs = match it with NType { attrs; _ } | NVal { attrs; _ } -> attrs in
          if List.mem Nli.Sendable attrs then
            Some (i.imodule, it, List.find_map (function Nli.Audit r -> Some r | _ -> None) attrs |> Option.value ~default:"")
          else None)
        i.iitems)
    f.imports

let trust f = (List.length (unsafe_sites f), List.length (audited f))

type audit_entry = { kind : [ `Unsafe | `Audit ]; span : Loc.span; path : int list; ty : string; reason : string }

(* an assertion's text: [(val Z.of_int : (-> int t))], [(type Z.t opaque)] *)
let item_text m (it : Nli.item) =
  match it with
  | NVal { name; ty; _ } -> Printf.sprintf "(val %s.%s : %s)" m name (Ast.ty_text ty)
  | NType { name; params; def; _ } ->
      let n = m ^ "." ^ name in
      let head = if params = [] then n else "(" ^ String.concat " " (n :: params) ^ ")" in
      Printf.sprintf "(type %s %s)" head (match def with None -> "opaque" | Some d -> Ast.tydef_text d)

let audit_entries (f : file) =
  let sites =
    List.map
      (fun ((e : expr), reason) -> { kind = `Unsafe; span = e.loc; path = e.path; ty = Ty.to_string e.ty; reason })
      (unsafe_sites f)
  in
  let items =
    List.map
      (fun (m, (it : Nli.item), reason) ->
        let span, path = match it with NType { span; path; _ } | NVal { span; path; _ } -> (span, path) in
        { kind = `Audit; span; path; ty = item_text m it; reason })
      (audited f)
  in
  List.stable_sort (fun a b -> by_offset a.span b.span) (sites @ items)

let denied (f : file) =
  List.map
    (fun ((e : expr), _) ->
      Diag.make ~code:"send/unsafe-denied" ~span:e.loc ~path:e.path
        ~fixes:[ hint "remove the unsafe_sendable and make the value sendable (an atomic, a mutex, or a copy)" ]
        "unsafe_sendable is denied by --deny-unsafe")
    (unsafe_sites f)

let check_file ?(deny_unsafe = false) ?(forms = []) (f : file) : Diag.t list =
  let genv = Grade.env f in
  let ctx = Mode.make genv f in
  let table = Hashtbl.create 256 in
  let rec index (s : Sexp.t) =
    if not (Hashtbl.mem table s.path) then Hashtbl.replace table s.path s;
    match s.node with List (_, l) -> List.iter index l | Atom _ -> ()
  in
  List.iter index forms;
  let annots = Hashtbl.create 16 in
  List.iter (fun (k, w) -> Hashtbl.replace annots k w) f.annots;
  let st =
    { ctx; genv; out = []; heads = Hashtbl.create 64; inits = Hashtbl.create 64; mismatches = []; pushed = Hashtbl.create 256;
      lost = Hashtbl.create 8; forms = table; annots; wf = Hashtbl.create 8; fibers = []; fiber_seen = Hashtbl.create 4; fns = fn_forms f }
  in
  site4_tops st f;
  site6 st f;
  forbidden_items st f;
  roots st f;
  Mode.iter ctx f (visit st);
  lock_not_applied st f;
  par_in_lock st f;
  lock_order st f;
  (* Mode's conflicts and site 1's, once per (path, message) *)
  let seen = Hashtbl.create 8 in
  let conflicts =
    List.filter_map
      (fun (s, p, msg) ->
        if Hashtbl.mem seen (p, msg) then None
        else (
          Hashtbl.replace seen (p, msg) ();
          Some
            (Diag.make ~code:"send/mode-mismatch" ~span:s ~path:p
               ~fixes:[ hint "annotate the parameter (sendable (-> ..)) or apply the function directly" ]
               msg)))
      (List.map (fun (s, p, _, msg) -> (s, p, msg)) (Mode.conflicts ctx)
      @ List.rev_map (fun ((e : expr), msg) -> (e.loc, e.path, msg)) st.mismatches)
  in
  Diag.sort (List.rev st.out @ conflicts @ if deny_unsafe then denied f else [])
