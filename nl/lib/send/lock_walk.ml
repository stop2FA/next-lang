(* Lock bodies: see lock_walk.mli. *)

open Tast

type body = { call : expr; mutex : expr; fn : expr; exprs : expr list; run : expr list }

let is_lock (f : expr) =
  match Mode.prelude_qname f with Some [ "Mutex"; ("with_lock" | "swap_lock") ] -> true | _ -> false

(* The lexical scope of local function binders: a let/letrec-bound function by its spelling, or
   [None] where a binder of the same spelling that is not one shadows it. [denv] is the scope its
   body sees. *)
type def = { key : string; body : expr; denv : env Lazy.t; init : bool; arity : int }
and env = (string * def option) list

let rec pat_vars (p : pat) =
  match p with
  | PWild | PLit _ -> []
  | PVar x -> [ x ]
  | PCtor (_, ps, _, _, _) | PList ps | PTuple ps | POr ps -> List.concat_map pat_vars ps
  | PCons (a, b) -> pat_vars a @ pat_vars b
  | PRecord (fs, _) -> List.map (fun (_, x, _) -> x) fs
  | PAs (p, x) -> x :: pat_vars p

(* the parameter count of a lambda literal initialiser (0 for any other: it is never followed) *)
let lambda_arity (e : expr) = match e.e with Lambda (ps, _) -> List.length ps | _ -> 0

let shadow names env = List.map (fun n -> (n, None)) names @ env
let lookup env ml = match List.assoc_opt ml env with Some d -> d | None -> None
let is_arrow t = match Ty.repr t with Ty.TArrow _ -> true | _ -> false
let node_key prefix (e : expr) =
  Printf.sprintf "%s:%s:%d:%d:%s" prefix e.loc.file e.loc.start.off e.loc.stop.off (String.concat "," (List.map string_of_int e.path))

(* [f env e] at every subexpression of [e], parents first, with the local scope in force there; with
   [~defs:false], not into the body of a lambda literal or of a letrec-bound function, which are only
   defined there, so the walk is the direct execution path *)
let rec walk ?(defs = true) env (f : env -> expr -> unit) (e : expr) =
  f env e;
  let walk env f e = walk ~defs env f e in
  let go = walk env f in
  match e.e with
  | Lit _ | Var _ | Todo _ | Unreachable | Omit -> ()
  | Ctor { args; _ } | List args | Tuple args | Do args -> List.iter go args
  | App (x, xs) -> go x; List.iter go xs
  | Record (fs, _) -> List.iter (fun (_, x) -> go x) fs
  | Update (x, fs, _) -> go x; List.iter (fun (_, y) -> go y) fs
  | Field (x, _, _, _) | Deref x | Ref x | Coerce (x, _) | Assert (x, _) | Assume x | Unsafe (x, _) -> go x
  | RuntimeCheck (_, p, k) -> go p; go k
  | Lambda (ps, b) -> if defs then walk (shadow (List.map fst ps) env) f b
  | Let (bs, b) ->
      let env =
        List.fold_left
          (fun env (p, (x : expr)) ->
            walk env f x;
            match p with
            | PVar n when is_arrow x.ty ->
                let outer = env in
                (n, Some { key = node_key "let" x; body = x; denv = lazy outer; init = true; arity = lambda_arity x }) :: env
            | p -> shadow (pat_vars p) env)
          env bs
      in
      walk env f b
  | LetQ { binds; body; _ } ->
      let env = List.fold_left (fun env (p, x, _) -> walk env f x; shadow (pat_vars p) env) env binds in
      walk env f body
  | Letrec (fs, b) ->
      let rec genv =
        lazy
          (List.map
             (fun (n, ps, _, (x : expr)) -> (n, Some { key = node_key "letrec" x; body = x; denv = lazy (shadow (List.map fst ps) (Lazy.force genv)); init = false; arity = List.length ps }))
             fs
          @ env)
      in
      let g = Lazy.force genv in
      if defs then List.iter (fun (_, ps, _, x) -> walk (shadow (List.map fst ps) g) f x) fs;
      walk g f b
  | If (a, b, c) -> go a; go b; go c
  | Match (s, cls) ->
      go s;
      List.iter
        (fun (c : clause) ->
          let env = shadow (pat_vars c.pat) env in
          Option.iter (walk env f) c.guard;
          walk env f c.body)
        cls
  | Set (a, b) | Div (a, b) | Rem (a, b) | SetField (a, _, b, _) -> go a; go b
  | Parallel { pool; binds; body } ->
      go pool;
      List.iter (fun (_, x) -> go x) binds;
      walk (shadow (List.map fst binds) env) f body

(* the file's same-file named functions by definition path: fn and measure bodies, arrow-typed
   val initialisers *)
let named (file : file) =
  let tbl = Hashtbl.create 32 in
  let rec go mp tops =
    List.iter
      (function
        | TFn fs -> List.iter (fun (fn : fn) -> Hashtbl.replace tbl (mp @ [ fn.name ]) fn.body) fs
        | TMeasure fn -> Hashtbl.replace tbl (mp @ [ fn.name ]) fn.body
        | TVal { name; ty; body; _ } when is_arrow ty -> Hashtbl.replace tbl (mp @ [ name ]) body
        | TModule { name; body; _ } | TFunctor { name; body; _ } -> go (mp @ [ name ]) body
        | _ -> ())
      tops
  in
  go [] file.tops;
  tbl

(* the root expressions in source order (contracts and logic items are not run) *)
let rec roots acc = function
  | TFn fs -> List.fold_left (fun acc (f : fn) -> f.body :: acc) acc fs
  | TMeasure f -> f.body :: acc
  | TVal { body; _ } | TTest (_, body) | TTestIo (_, body) -> body :: acc
  | TProperty p -> List.rev_append (List.map snd p.binds @ [ p.body ]) acc
  | TModule { body; _ } | TFunctor { body; _ } -> List.fold_left roots acc body
  | TPred _ | TQualifier _ | TInvariant _ | TType _ | TModuleApp _ | TSig _ | TOpen _ -> acc

(* [fn] and every subexpression, following references to same-file named functions *)
let reach tops env (fn : expr) =
  let visited = Hashtbl.create 8 in
  let acc = ref [] in
  let rec visit env e =
    walk env
      (fun env (x : expr) ->
        acc := x :: !acc;
        let follow key body denv =
          if not (Hashtbl.mem visited key) then (
            Hashtbl.replace visited key ();
            visit denv body)
        in
        match x.e with
        | Var { def = Some p; _ } -> (
            match Hashtbl.find_opt tops p with Some b -> follow ("top:" ^ String.concat "." p) b [] | None -> ())
        | Var { ml; def = None; nli = None; _ } -> (
            match lookup env ml with Some d -> follow d.key d.body (Lazy.force d.denv) | None -> ())
        | _ -> ())
      e
  in
  visit env fn;
  List.rev !acc

(* the run tables: a fn or measure body runs as written; an arrow-typed val's initialiser is a
   function value, whose lambda's body runs when it is called *)
let named_run (file : file) =
  let tbl = Hashtbl.create 32 in
  let rec go mp tops =
    List.iter
      (function
        | TFn fs -> List.iter (fun (fn : fn) -> Hashtbl.replace tbl (mp @ [ fn.name ]) (fn.body, false, List.length fn.params)) fs
        | TMeasure fn -> Hashtbl.replace tbl (mp @ [ fn.name ]) (fn.body, false, List.length fn.params)
        | TVal { name; ty; body; _ } when is_arrow ty -> Hashtbl.replace tbl (mp @ [ name ]) (body, true, lambda_arity body)
        | TModule { name; body; _ } | TFunctor { name; body; _ } -> go (mp @ [ name ]) body
        | _ -> ())
      tops
  in
  go [] file.tops;
  tbl

(* the direct execution path of a lock body: the function argument called,
   then every expression not under a lambda literal, following each same-file named function in head
   position of a saturated application (an under-saturated one only builds a closure) and the body
   argument of a nested lock call, which the lock runs; a function's arity is its parameter count
   (an omitted optional argument is [Omit], so argument counts line up) *)
let run tops env (fn : expr) =
  let visited = Hashtbl.create 8 in
  let acc = ref [] in
  let rec follow key body denv ~init =
    if not (Hashtbl.mem visited key) then (
      Hashtbl.replace visited key ();
      (* an initialiser runs where it is bound, not when the function is called: only a lambda
         literal's body is on the path *)
      if init then match body.e with Lambda (ps, b) -> path (shadow (List.map fst ps) denv) b | _ -> ()
      else path denv body)
  (* [runs arity]: the application of [h] with the arguments at hand runs its body *)
  and named env (h : expr) (runs : int -> bool) =
    match h.e with
    | Var { def = Some p; _ } -> (
        match Hashtbl.find_opt tops p with
        | Some (b, init, ar) when runs ar -> follow ("top:" ^ String.concat "." p) b [] ~init
        | _ -> ())
    | Var { ml; def = None; nli = None; _ } -> (
        match lookup env ml with Some d when runs d.arity -> follow d.key d.body (Lazy.force d.denv) ~init:d.init | _ -> ())
    | _ -> ()
  (* [e] is called with one argument (the lock's contents): a lambda literal's body runs; a named
     function of arity 1 runs, and so does a named function applied to all its arguments but the
     last (the lock completes it); any other function expression (a call returning a closure) is
     evaluated before the call, outside it, and contributes nothing *)
  and call env (e : expr) =
    match e.e with
    | Lambda (ps, b) -> path (shadow (List.map fst ps) env) b
    | Var _ -> named env e (fun ar -> ar = 1)
    | App (h, args) -> named env h (fun ar -> List.length args + 1 = ar)
    | _ -> ()
  and path env e =
    walk ~defs:false env
      (fun env (x : expr) ->
        acc := x :: !acc;
        match x.e with
        | App (h, _ :: fn :: _) when is_lock h -> call env fn
        | App (h, args) -> named env h (fun ar -> List.length args >= ar)
        | _ -> ())
      e
  in
  call env fn;
  List.rev !acc

let bodies (file : file) =
  let tops = named file and rtops = named_run file in
  let found = ref [] in
  List.iter
    (walk []
       (fun env (e : expr) ->
         match e.e with
         | App (h, mutex :: fn :: _) when is_lock h -> found := (e, mutex, fn, env) :: !found
         | _ -> ()))
    (List.rev (List.fold_left roots [] file.tops));
  List.rev_map (fun (call, mutex, fn, env) -> { call; mutex; fn; exprs = reach tops env fn; run = run rtops env fn }) !found

let rec mutex_key (e : expr) =
  match e.e with
  | Var { def = Some p; _ } -> Some ("top:" ^ String.concat "." p)
  | Var { ml; path; nli = Some _; _ } -> Some ("nli:" ^ String.concat "." (path @ [ ml ]))
  | Var { ml; _ } -> Some ("local:" ^ ml)
  | Field (x, f, _, _) -> Option.map (fun k -> k ^ "." ^ f) (mutex_key x)
  | _ -> None

let unapplied (file : file) =
  let heads = Hashtbl.create 8 and refs = ref [] in
  List.iter
    (walk []
       (fun _ (e : expr) ->
         match e.e with
         | App (h, _ :: _ :: _) when is_lock h -> Hashtbl.replace heads (h.loc, h.path) ()
         | _ -> if is_lock e then refs := e :: !refs))
    (List.rev (List.fold_left roots [] file.tops));
  List.rev (List.filter (fun (e : expr) -> not (Hashtbl.mem heads (e.loc, e.path))) !refs)

(* ---------- declared lock levels ---------- *)

let rec arrow_labels t = match Ty.repr t with Ty.TArrow (l, _, r) -> l :: arrow_labels r | _ -> []
let rec uncoerce (e : expr) = match e.e with Coerce (x, _) -> uncoerce x | _ -> e

(* the literal [~level] of a direct application of the prelude [Mutex.new] (by resolution); a
   supplied optional argument is [Some e] in the typed tree *)
let new_level (init : expr) =
  match (uncoerce init).e with
  | App (h, args) when Mode.prelude_qname h = Some [ "Mutex"; "new" ] ->
      List.find_map
        (fun (l, (a : expr)) ->
          match (l, a.e) with
          | Ty.Optional "level", Ctor { ml = "Some"; args = [ v ]; _ } -> (
              (* only a positive literal is a level: the runtime treats [level <= 0] as unlevelled *)
              match (uncoerce v).e with Lit (Ast.LInt n) when n > 0 -> Some n | _ -> None)
          | _ -> None)
        (try List.combine (arrow_labels h.ty) args with Invalid_argument _ -> [])
  | _ -> None

let levels (file : file) =
  (* per key: the literal levels seen, or [None] once a binder of the key is anything but a
     levelled let (a parameter, a pattern variable, an unlevelled let) *)
  let tbl : (string, int list option) Hashtbl.t = Hashtbl.create 16 in
  let note key lvl =
    match (Hashtbl.find_opt tbl key, lvl) with
    | Some None, _ -> ()
    | _, None -> Hashtbl.replace tbl key None
    | None, Some n -> Hashtbl.replace tbl key (Some [ n ])
    | Some (Some ns), Some n -> Hashtbl.replace tbl key (Some (n :: ns))
  in
  let local n = "local:" ^ n in
  let unknown names = List.iter (fun n -> note (local n) None) names in
  let binders =
    walk []
      (fun _ (e : expr) ->
        match e.e with
        | Lambda (ps, _) -> unknown (List.map fst ps)
        | Let (bs, _) ->
            List.iter
              (fun (p, x) -> match p with PVar n -> note (local n) (new_level x) | p -> unknown (pat_vars p))
              bs
        | LetQ { binds; _ } -> List.iter (fun (p, _, _) -> unknown (pat_vars p)) binds
        | Letrec (fs, _) -> List.iter (fun (n, ps, _, _) -> unknown (n :: List.map fst ps)) fs
        | Match (_, cls) -> List.iter (fun (c : clause) -> unknown (pat_vars c.pat)) cls
        | Parallel { binds; _ } -> unknown (List.map fst binds)
        | _ -> ())
  in
  let rec go mp tops =
    List.iter
      (function
        | TFn fs ->
            List.iter
              (fun (fn : fn) ->
                unknown (List.map fst fn.params);
                binders fn.body;
                List.iter (function POptional (_, Some d) -> binders d | _ -> ()) fn.labels;
                List.iter (fun (_, c) -> binders c) fn.contracts)
              fs
        | TMeasure fn -> unknown (List.map fst fn.params); binders fn.body
        | TPred { params; body; _ } | TQualifier { params; body; _ } | TInvariant { params; body; _ } ->
            unknown (List.map fst params); binders body
        | TVal { name; body; _ } ->
            (match new_level body with
            | Some n -> Hashtbl.replace tbl ("top:" ^ String.concat "." (mp @ [ name ])) (Some [ n ])
            | None -> ());
            binders body
        | TTest (_, body) | TTestIo (_, body) -> binders body
        | TProperty p -> unknown (List.map fst p.binds); List.iter (fun (_, x) -> binders x) p.binds; binders p.body
        | TModule { name; body; _ } | TFunctor { name; body; _ } -> go (mp @ [ name ]) body
        | TType _ | TModuleApp _ | TSig _ | TOpen _ -> ())
      tops
  in
  go [] file.tops;
  fun (e : expr) ->
    match Option.bind (mutex_key e) (Hashtbl.find_opt tbl) with
    | Some (Some (n :: ns)) when List.for_all (( = ) n) ns -> Some n
    | _ -> None
