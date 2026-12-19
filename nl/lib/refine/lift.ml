(* Measure lifting (spec 06 §3.1-§3.3). See the .mli. *)
open Logic

(* ---------- sorts as trees ---------- *)

(* A sort name ([Logic.sort_of_ty]'s rendering of a type) as a tree: [tree<list<int>>] is
   [N ("tree", [N ("list", [N ("int", [])])])]. *)
type st = N of string * st list

let rec render (N (n, args)) = match args with [] -> n | _ -> n ^ "<" ^ String.concat "," (List.map render args) ^ ">"

let parse_name s =
  let n = String.length s in
  let rec node i =
    let j = ref i in
    while !j < n && not (String.contains "<,>" s.[!j]) do incr j done;
    let name = String.sub s i (!j - i) in
    if !j < n && s.[!j] = '<' then
      let rec args k acc =
        let a, k = node k in
        if k < n && s.[k] = ',' then args (k + 1) (a :: acc) else (List.rev (a :: acc), if k < n && s.[k] = '>' then k + 1 else k)
      in
      let a, k = args (!j + 1) [] in
      (N (name, a), k)
    else (N (name, []), !j)
  in
  let t, _ = node 0 in
  (* a name the grammar does not round-trip (a row payload with type arguments) is opaque *)
  if render t = s then t else N (s, [])

let st_of_sort = function Int -> N ("int", []) | Bool -> N ("bool", []) | U s -> parse_name s
let sort_of_st t = match render t with "int" -> Int | "bool" -> Bool | s -> U s
let head (N (n, _)) = n

(* [t] with its unbound variables replaced by [sub] (others named ['id], as [Logic.sort_of_ty]). *)
let rec st_of_ty sub (t : Ty.t) =
  match Ty.repr t with
  | TVar { contents = Unbound (id, _) } -> ( match List.assoc_opt id sub with Some s -> s | None -> N ("'" ^ string_of_int id, []))
  | TVar { contents = Link t } -> st_of_ty sub t
  | TCon (p, []) when Ty.is_abstract p -> N (sort_name (sort_of_ty t), [])  (* its own sort, [$abs<id>] (Logic.ty_name) *)
  | TCon (p, ts) -> N (Ty.path_to_string p, List.map (st_of_ty sub) ts)
  | TArrow (_, a, r) -> N ("fn", [ st_of_ty sub a; st_of_ty sub r ])
  | TTuple ts -> N ("tuple", List.map (st_of_ty sub) ts)
  | TRow _ -> N (sort_name (sort_of_ty t), [])

let sort_of_ty_in sub t = sort_of_st (st_of_ty sub t)

(* Match the pattern type [t] (its unbound variables are pattern variables) against [s]. *)
let rec match_ty sub (t : Ty.t) (N (n, args) as s) =
  let all ts = if List.length ts <> List.length args then None else List.fold_left2 (fun acc t a -> Option.bind acc (fun sub -> match_ty sub t a)) (Some sub) ts args in
  match Ty.repr t with
  | TVar { contents = Unbound (id, _) } -> (
      match List.assoc_opt id sub with Some s' -> if s' = s then Some sub else None | None -> Some ((id, s) :: sub))
  | TVar { contents = Link t } -> match_ty sub t s
  | TCon (p, []) when Ty.is_abstract p -> if sort_name (sort_of_ty t) = n && args = [] then Some sub else None
  | TCon (p, ts) -> if Ty.path_to_string p = n then all ts else None
  | TArrow (_, a, r) -> if n = "fn" then all [ a; r ] else None
  | TTuple ts -> if n = "tuple" then all ts else None
  | TRow _ -> if render (st_of_ty [] t) = render s then Some sub else None

(* ---------- measures ---------- *)

type arm = {
  pat : Tast.pat;
  guarded : bool;
  body : Sexp.t option;  (* the arm body quoted back to surface syntax; None outside the grammar's shapes *)
  occ : (string * Ty.t) list;  (* the type of each pattern variable at its first occurrence in the body *)
  self : bool;  (* the body applies the measure being defined *)
  lprop : prop option;  (* a generated measure's arm, [(= %res body)] over its pattern and parameter names *)
}

type measure = {
  name : string;  (* canonical: module path and name joined with "." *)
  qpath : string list;
  mp : string list;  (* the module the measure is written in *)
  pname : string;  (* the parameter: in an arm body it is the matched value *)
  params : Ty.t list;  (* the parameter type; the prelude's alen has two *)
  extras : (string * Ty.t) list;  (* the extra parameters, [] for most *)
  ret : Ty.t;
  arms : arm list;
  mutable nonneg : bool;
  gen : gen option;  (* a measure generated from the quantifier sugar *)
}

(* A generated measure ranges over [gsort] ([list<T>]) with result [gret] ([bool], or [int] for a
   sum); [params] and [ret] are not consulted. *)
and gen = { gquant : Pred.quant; gsort : sort; gret : sort }

type env = {
  defs : Tydefs.t;
  prelude : measure list;  (* len, alen, slen *)
  user : measure list;  (* the file's, in declaration order *)
  consts : (string list * int) list;  (* qualified logic constants *)
  mutable gens : measure list;  (* the generated measures, in numbering order *)
  qnames : (string, string) Hashtbl.t;  (* a generated measure's key -> its name *)
  mutable occs : Pred.quant list;  (* every quantifier lowered so far, newest first *)
}

(* The spelling of a name Infer resolved to the top-level item [q] ({!Tast.Var}'s [def],
   {!Tast.file.pnames}): [%] and its canonical name, which no written name can be (nl identifiers
   never contain [%]); the scope always has it. *)
let resolved q = "%" ^ String.concat "." q

let sx node = { Sexp.node; span = Loc.dummy; path = []; mark = None; origin = None }
let atom k s = sx (Sexp.Atom (k, s))
let list xs = sx (Sexp.List (Paren, xs))
let ident s = atom Ident s

(* A variable as written: a prelude value's [ml] is already its dotted path ([List.length]), except
   [Iarray.length], whose [ml] is its shim. *)
let written ml path =
  if ml = "Nl_rt.Iarray.length" then "Iarray.length"
  else if path = [] || String.contains ml '.' then ml else String.concat "." (path @ [ ml ])

(* What a measure body's names may denote (Measure.binding, from Infer's resolution): the file's
   measures, its logic constants, and the arm's locals (its pattern variables and the parameter). *)
type names = {
  measures : string list list;
  cnames : string list list;  (* the logic constants' qualified paths *)
  locals : string list;
}

(* Typed program code back to the s-expression it was written as, for the shapes the predicate
   grammar can contain; [None] for anything else. Names resolve by binding, not spelling: a bare
   variable must be a local or a logic constant no local shadows; an application head a declared
   measure or a prelude grammar function (a program fn or a function-valued local spelled [len] is
   not the measure). *)
let rec quote nm (e : Tast.expr) : Sexp.t option =
  let all xs = List.fold_right (fun x acc -> Option.bind acc (fun l -> Option.map (fun x -> x :: l) (quote nm x))) xs (Some []) in
  match e.e with
  | Lit (LInt n) -> Some (atom Int (string_of_int n))
  | Lit (LBool b) -> Some (atom Bool (string_of_bool b))
  | Var { ml; path; def; _ } -> (
      match Measure.binding ~locals:nm.locals def path ml with
      | Local -> Some (ident ml)
      | Top p when List.mem p nm.cnames -> Some (ident (resolved p))
      | _ -> None)
  | App ({ e = Var { ml; path; def; _ }; _ }, args) -> (
      match Measure.head ~names:nm.measures ~locals:nm.locals def path ml with
      | `Measure p -> Option.map (fun xs -> list (ident (resolved p) :: xs)) (all args)
      | `Prelude -> Option.map (fun xs -> list (ident (written ml path) :: xs)) (all args)
      | `Other -> None)
  (* a qualified label is quoted with the record type's full module path, resolved at check time *)
  | Field (r, f, _, fp) -> Option.map (fun q -> list [ ident "."; q; ident (match (fp, Ty.repr r.ty) with [], _ -> f | _, TCon (p, _) when p.modpath <> [] -> String.concat "." (p.modpath @ [ f ]) | _ -> String.concat "." (fp @ [ f ])) ]) (quote nm r)
  | If (c, a, b) -> Option.map (fun xs -> list (ident "if" :: xs)) (all [ c; a; b ])
  | Div (a, b) -> Option.map (fun xs -> list (ident "/" :: xs)) (all [ a; b ])
  | Rem (a, b) -> Option.map (fun xs -> list (ident "mod" :: xs)) (all [ a; b ])
  | Coerce (x, _) | Unsafe (x, _) -> quote nm x
  | _ -> None

let rec pat_vars : Tast.pat -> string list = function
  | PWild | PLit _ -> []
  | PVar x -> [ x ]
  | PCtor (_, ps, _, _, _) | PList ps | PTuple ps | POr ps -> List.concat_map pat_vars ps
  | PCons (a, b) -> pat_vars a @ pat_vars b
  | PRecord (fs, _) -> List.map (fun (_, v, _) -> v) fs
  | PAs (p, x) -> pat_vars p @ [ x ]

let user_measure ~names ~cnames ~mp (f : Tast.fn) =
  let qpath = mp @ [ f.name ] in
  let pname = match f.params with (x, _) :: _ -> x | _ -> "%param" in
  let extras = match f.params with _ :: ks -> ks | [] -> [] in
  let arms =
    match (f.params, f.body.e) with
    | (x, _) :: _, Match ({ e = Var { ml; path = []; _ }; _ }, cls) when ml = x ->
        List.map
          (fun (cl : Tast.clause) ->
            let vars = pat_vars cl.pat in
            let nm = { measures = names; cnames; locals = (x :: vars) @ List.map fst extras } in
            let occ = ref [] and self = ref false in
            Infer.iter_expr
              (fun (e : Tast.expr) ->
                match e.e with
                | Var { ml; path = []; _ } when List.mem ml vars && not (List.mem_assoc ml !occ) -> occ := (ml, e.ty) :: !occ
                | App ({ e = Var { ml; path; def; _ }; _ }, _)
                  when Measure.head ~names ~locals:nm.locals def path ml = `Measure qpath ->
                    self := true
                | _ -> ())
              cl.body;
            { pat = cl.pat; guarded = cl.guard <> None; body = quote nm cl.body; occ = List.rev !occ; self = !self; lprop = None })
          cls
    | _ -> []
  in
  let param = match f.params with (_, t) :: _ -> t | _ -> Ty.unit_ in
  { name = String.concat "." qpath; qpath; mp; pname; params = [ param ]; extras; ret = f.ret; arms; nonneg = false; gen = None }

let fresh () = Ty.TVar (ref (Ty.Unbound (Ty.fresh_id (), 1)))

let prelude_measures () =
  let builtin name params arms = { name; qpath = [ name ]; mp = []; pname = "%l"; params; extras = []; ret = Ty.int_; arms; nonneg = true; gen = None } in
  let a = fresh () in
  let len_arms =
    [ { pat = PList []; guarded = false; body = Some (atom Int "0"); occ = []; self = false; lprop = None };
      { pat = PCons (PWild, PVar "t"); guarded = false; body = Some (list [ ident "+"; atom Int "1"; list [ ident "len"; ident "t" ] ]);
        occ = [ ("t", Ty.list_ a) ]; self = true; lprop = None } ]
  in
  let e = fresh () in
  [ builtin "len" [ Ty.list_ a ] len_arms;
    builtin "alen" [ Ty.TCon ({ modpath = []; name = "array" }, [ e ]); Ty.TCon ({ modpath = []; name = "iarray" }, [ e ]) ] [];
    builtin "slen" [ Ty.string_ ] [] ]

let rec collect ~names ~cnames mp (ts : Tast.top list) =
  List.concat_map
    (function
      | Tast.TMeasure f -> [ user_measure ~names ~cnames ~mp f ]
      | TFn fs -> List.filter_map (fun (f : Tast.fn) -> if List.mem (mp @ [ f.name ]) names then Some (user_measure ~names ~cnames ~mp f) else None) fs
      | TModule { name; body; _ } | TFunctor { name; body; _ } -> collect ~names ~cnames (mp @ [ name ]) body
      | _ -> [])
    ts

let rec consts mp (ts : Tast.top list) =
  List.concat_map
    (function
      | Tast.TVal { name; ty; body = { e = Lit (LInt n); _ }; _ } when Ty.equal ty Ty.int_ -> [ (mp @ [ name ], n) ]
      | TModule { name; body; _ } | TFunctor { name; body; _ } -> consts (mp @ [ name ]) body
      | _ -> [])
    ts

(* The measure's instance at argument sort [s]: the substitution of its parameter type and its
   result sort. *)
let instance m s =
  match m.gen with
  | Some g -> if s = g.gsort then Some ([], g.gret) else None
  | None ->
  let st = st_of_sort s in
  List.find_map (fun p -> Option.map (fun sub -> (sub, sort_of_ty_in sub m.ret)) (match_ty [] p st)) m.params

let all env = env.prelude @ env.user @ env.gens

(* The measure's signature as a {!Pred.scope} entry: its first argument's sort selects the instance;
   the extra arguments must have the extra parameters' sorts there. *)
let sig_of m = function
  | s :: rest when List.length rest = List.length m.extras -> (
      match instance m s with
      | Some (sub, r) when List.for_all2 (fun (_, t) s' -> sort_of_ty_in sub t = s') m.extras rest -> Some r
      | _ -> None)
  | _ -> None

let find env q = List.find_opt (fun m -> m.qpath = q) (all env)
let param_arity env q = match find env q with Some m -> List.length m.extras | None -> 0

(* [ext]: a parametric measure's arm may also multiply non-negative
   parts: [mul] products and a literal factor [k >= 0]. An unparametric measure keeps the rule of
   06 §3.2 exactly ([ext] is false for it). Either way a part that mentions an extra parameter is
   not non-negative: the fact never depends on the extra arguments. *)
let nonneg_term ?(ext = false) ok =
  let rec go = function
    | Num k -> k >= 0
    | Add (a, b) -> go a && go b
    | Measure (m, Int, _) -> ok m
    | MulU (a, b) when ext -> go a && go b
    | Scale (k, a) when ext -> k >= 0 && go a
    | _ -> false
  in
  go

(* ---------- generated measures ---------- *)

let res = "%res"

let gen_quant m = Option.map (fun g -> g.gquant) m.gen

(* The measure [name] of quantifier [q]: arms [([] true) ((:: %x %t) (and p (name %t %k1 ..)))] for
   forall ([false], [or] for exists; [0], [+] for sum), the element [%x] and the parameters [%ki] put
   for the positional names; never callable, its pattern variables [%]-named. *)
let add_gen env name (q : Pred.quant) =
  let ks = List.mapi (fun i _ -> "%k" ^ string_of_int (i + 1)) q.psorts in
  let body = subst ((Pred.pos_elem, Var "%x") :: List.mapi (fun i k -> (Pred.pos_param i, Var k)) ks) q.body in
  let ret = if q.kind = Sum then Int else Bool in
  let self = Measure (name, ret, Var "%t" :: List.map (fun k -> Var k) ks) in
  let r = Var res in
  let summand = match body with Eq (Var _, e) -> e | _ -> Num 0 in
  let nil, cons =
    match q.kind with
    | Forall -> (Iff (Holds r, True), Iff (Holds r, And [ body; Holds self ]))
    | Exists -> (Iff (Holds r, False), Iff (Holds r, Or [ body; Holds self ]))
    | Sum -> (Eq (r, Num 0), Eq (r, Add (summand, self)))
  in
  let arm pat lprop = { pat; guarded = false; body = None; occ = []; self = true; lprop = Some lprop } in
  let ok n = n = name || List.exists (fun m -> m.nonneg && m.name = n) (all env) in
  let nonneg = q.kind = Sum && nonneg_term ~ext:(ks <> []) ok summand in
  let m =
    { name; qpath = [ name ]; mp = []; pname = "%l"; params = []; extras = List.map (fun k -> (k, Ty.unit_)) ks; ret = Ty.unit_;
      arms = [ arm (PList []) nil; arm (PCons (PVar "%x", PVar "%t")) cons ]; nonneg;
      gen = Some { gquant = q; gsort = U ("list<" ^ sort_name q.elem ^ ">"); gret = ret } }
  in
  env.gens <- env.gens @ [ m ];
  Hashtbl.replace env.qnames q.key name

(* The name of quantifier [q]'s measure: the one its key already has, else the next of its kind. *)
let lower env (q : Pred.quant) =
  env.occs <- q :: env.occs;
  match Hashtbl.find_opt env.qnames q.key with
  | Some g -> g
  | None ->
      let n = 1 + List.length (List.filter (fun m -> match gen_quant m with Some g -> g.kind = q.kind | None -> false) env.gens) in
      let g = Printf.sprintf "%%%s_%d" (Pred.kind_name q.kind) n in
      add_gen env g q;
      g

let occurrences env = List.rev env.occs
let quantifiers env = List.filter_map (fun m -> Option.map (fun (q : Pred.quant) -> (m.name, q.written)) (gen_quant m)) env.gens

let unpercent s = String.concat "" (String.split_on_char '%' s)

(* The binder and its type as written in a quantifier. *)
let written_binder (w : Sexp.t) =
  match w.node with
  | List (Paren, [ _; { node = List (Paren, [ { node = List (Paren, [ x; _; t ]); _ } ]); _ }; _; _ ]) -> (unpercent (Sexp.to_string x), unpercent (Sexp.to_string t))
  | _ -> ("x", "_")

(* A generated measure's application read as the sugar it came from: a nullary pseudo-measure
   whose name is the text [forall ((x : T)) l p], printed in parentheses. *)
let sugar_term env =
  let rec f = function
    | Measure (g, s, l :: ks) -> (
        match List.find_opt (fun m -> m.name = g) env.gens with
        | Some { gen = Some { gquant = q; _ }; _ } when List.length ks = List.length q.psorts ->
            let x, ty = written_binder q.written in
            let ks = List.map (map_term f) ks in
            (* a printed parameter that mentions the binder's name would be captured;
               the binder is printed primed (x', x'', ...) until no parameter mentions it *)
            let words = List.concat_map (fun k -> String.split_on_char ' ' (String.map (function '(' | ')' | '[' | ']' -> ' ' | c -> c) (term_to_surface k))) ks in
            let rec fresh x = if List.mem x words then fresh (x ^ "'") else x in
            let x = fresh x in
            let body = subst ((Pred.pos_elem, Var x) :: List.mapi (fun i k -> (Pred.pos_param i, k)) ks) q.body in
            let text = match (q.kind, body) with Sum, Eq (_, e) -> term_to_surface e | _ -> to_surface body in
            Some (Measure (Printf.sprintf "%s ((%s : %s)) %s %s" (Pred.kind_name q.kind) x ty (term_to_surface (map_term f l)) text, s, []))
        | _ -> None)
    | _ -> None
  in
  f

let sugar env p = if env.gens = [] then p else map_prop (sugar_term env) p
let sugar_t env t = if env.gens = [] then t else map_term (sugar_term env) t

(* ---------- scope ---------- *)

(* The spellings of qualified path [q] visible from module [mp] that resolve to it, with the length
   of the prefix stripped (longer: more inner). *)
let spellings ~mp q =
  List.filter_map
    (fun k ->
      let prefix = List.filteri (fun i _ -> i < k) mp in
      let rec strip p q = match (p, q) with [], q -> Some q | x :: p, y :: q when x = y -> strip p q | _ -> None in
      match strip prefix q with Some (_ :: _ as rest) -> Some (String.concat "." rest, k) | _ -> None)
    (List.init (List.length mp + 1) Fun.id)

(* Written name -> value, innermost declaration first (the longest stripped prefix wins). *)
let visible ~mp (items : (string list * 'a) list) : (string * 'a) list =
  let cands = List.concat_map (fun (q, x) -> List.map (fun (w, k) -> (w, k, x)) (spellings ~mp q)) items in
  let best = Hashtbl.create 16 in
  List.iter
    (fun (w, k, x) -> match Hashtbl.find_opt best w with Some (k', _) when k' >= k -> () | _ -> Hashtbl.replace best w (k, x))
    cands;
  List.filter_map
    (fun (w, _, _) ->
      match Hashtbl.find_opt best w with
      | Some (_, x) ->
          Hashtbl.remove best w;
          Some (w, x)
      | None -> None)
    cands

(* The written name -> measure table at [mp]: the file's measures (user measures shadow the prelude's). *)
let measure_table env ~mp =
  let tbl = visible ~mp (List.map (fun m -> (m.qpath, m)) env.user) in
  tbl @ List.filter_map (fun m -> if List.mem_assoc m.name tbl then None else Some (m.name, m)) env.prelude

(* Every constructor of a variant other than list, with its type's path. *)
let ctor_types env =
  List.concat_map
    (fun (d : Tast.typedef) ->
      match d.ddef with
      | `Variant cs when not (d.dpath.modpath = [] && d.dpath.name = "list") ->
          List.map (fun (c, _) -> (c, Ty.path_to_string d.dpath)) cs
      | _ -> [])
    (Tydefs.all env.defs)

let fields env (s : sort) f : Pred.field option =
  let (N (n, args)) = st_of_sort s in
  match Tydefs.find env.defs n with
  | Some { dparams; ddef = `Record fs; _ } when List.length dparams = List.length args -> (
      match List.find_opt (fun (g, _, _) -> g = f) fs with
      | Some (_, t, m) -> Some { fsort = sort_of_ty_in (List.combine dparams args) t; mutable_ = m }
      | None -> None)
  | _ -> None

(* An item by its resolved spelling ({!resolved}), after [tbl]. *)
let with_resolved (items : (string list * 'a) list) (tbl : (string * 'a) list) = tbl @ List.map (fun (q, x) -> (resolved q, x)) items

let scope env ~mp ~binders : Pred.scope =
  let tbl = with_resolved (List.map (fun m -> (m.qpath, m)) env.user) (measure_table env ~mp) in
  let ms = List.map (fun (w, m) -> (w, sig_of m)) tbl in
  let ctors = ctor_types env in
  let is_c =
    List.sort_uniq compare (List.map fst ctors)
    |> List.map (fun c ->
           ( "is-" ^ c,
             function
             | [ s ] when List.mem (c, head (st_of_sort s)) ctors -> Some Bool
             | _ -> None ))
  in
  (* the logic-transparent prelude functions name the prelude measures whatever [mp] declares *)
  let pre n = sig_of (List.find (fun m -> m.name = n) env.prelude) in
  let transparent = [ ("List.length", pre "len"); ("Array.length", pre "alen"); ("Iarray.length", pre "alen"); ("String.length", pre "slen") ] in
  let canon w = match List.assoc_opt w tbl with Some m -> m.name | None -> w in
  let arity w = match List.assoc_opt w tbl with Some { extras = _ :: _ as ks; _ } -> Some (List.length ks) | _ -> None in
  { binders; consts = with_resolved env.consts (visible ~mp env.consts); measures = transparent @ ms @ is_c; preds = []; fields = fields env; canon; arity;
    quant = Some (lower env); tysort = (fun _ -> None) }

(* ---------- arms ---------- *)

(* The arm body as the formula [(= %res body)] over [binders], measure names canonical. *)
let arm_prop env m arm ~binders ~ret =
  match (arm.lprop, arm.body) with
  | Some p, _ -> Some p
  | None, None -> None
  | None, Some body -> (
      let sc = scope env ~mp:m.mp ~binders:((res, ret) :: binders) in
      match Pred.parse sc (list [ ident "="; ident res; body ]) with
      | Ok p -> Some p
      | Error _ -> None)

(* How [pat] relates to the values built by constructor [c] with [n] arguments: it cannot match
   them, it matches every one of them (binding variables to an argument or to the whole value), or
   it may match some. *)
type cls = No | All of (string * [ `Arg of int | `Self ]) list | Some_

let rec classify c n (p : Tast.pat) =
  let simple ps =
    if List.length ps <> n then Some_
    else
      let rec go i acc = function
        | [] -> All (List.rev acc)
        | Tast.PWild :: r -> go (i + 1) acc r
        | PVar x :: r -> go (i + 1) ((x, `Arg i) :: acc) r
        | _ -> Some_
      in
      go 0 [] ps
  in
  match p with
  | PWild -> All []
  | PVar x -> All [ (x, `Self) ]
  | PAs (p, x) -> ( match classify c n p with All b -> All (b @ [ (x, `Self) ]) | k -> k)
  | PCtor (c', ps, _, _, _) -> if c' <> c then No else simple ps
  | PCons (a, b) -> if c <> "::" then No else simple [ a; b ]
  | PList [] -> if c = "[]" then All [] else No
  | PList _ -> if c = "[]" then No else Some_
  | POr ps ->
      let rec go = function [] -> No | p :: r -> ( match classify c n p with No -> go r | k -> k) in
      go ps
  | PLit _ | PTuple _ | PRecord _ -> Some_

let base c = match String.rindex_opt c '.' with Some i -> String.sub c (i + 1) (String.length c - i - 1) | None -> c

(* The argument sorts of constructor [c] at result sort [s], and the other constructors. *)
let ctor_sig env c s =
  let (N (n, args)) = st_of_sort s in
  match Tydefs.find env.defs n with
  | Some { dparams; ddef = `Variant cs; _ } when List.length dparams = List.length args -> (
      match List.assoc_opt c cs with
      | Some targs ->
          let sub = List.combine dparams args in
          Some (List.map (sort_of_ty_in sub) targs, List.map fst cs, n)
      | None -> None)
  | _ -> None

let measure_eq env m ~c ~s ~arg_sorts ~v ~args ~extra =
  match instance m s with
  | None -> None
  | Some _ when List.length extra <> List.length m.extras -> None
  | Some (sub, ret) -> (
      let n = List.length args in
      let rec pick = function
        | [] -> None
        | arm :: rest -> (
            match classify c n arm.pat with
            | No -> pick rest
            | All b when not arm.guarded -> Some (arm, b)
            | All _ | Some_ -> None)
      in
      match pick m.arms with
      | None -> None
      | Some (arm, b) ->
          let where = function `Arg i -> (List.nth arg_sorts i, List.nth args i) | `Self -> (s, v) in
          (* the parameter is the matched value itself, unless a pattern variable shadows it *)
          let b = if List.mem_assoc m.pname b then b else b @ [ (m.pname, `Self) ] in
          let binders = List.map (fun (x, k) -> (x, fst (where k))) b in
          (* the extra parameters, unless a pattern variable shadows one *)
          let ks = List.filter (fun ((k, _), _) -> not (List.mem_assoc k b)) (List.combine m.extras extra) in
          let binders = binders @ List.map (fun ((k, t), _) -> (k, sort_of_ty_in sub t)) ks in
          Option.map
            (subst ((res, Measure (m.name, ret, v :: extra)) :: List.map (fun (x, k) -> (x, snd (where k))) b @ List.map (fun ((k, _), e) -> (k, e)) ks))
            (arm_prop env m arm ~binders ~ret))

let is_c c v = Holds (Measure ("is-" ^ c, Bool, [ v ]))

let ctor_eqs env ~ctor ~result_sort ~v ~args =
  let c = base ctor in
  match ctor_sig env c result_sort with
  | Some (arg_sorts, ctors, n) when List.length arg_sorts = List.length args ->
      (* a parametric measure has no equation here: its extra arguments are not known at the site *)
      let eqs = List.filter_map (fun m -> if m.extras <> [] then None else measure_eq env m ~c ~s:result_sort ~arg_sorts ~v ~args ~extra:[]) (all env) in
      let tags = if n = "list" then [] else is_c c v :: List.filter_map (fun d -> if d = c then None else Some (Not (is_c d v))) ctors in
      eqs @ tags
  | _ -> []

let match_hyps env ~scrutinee ~sort ~ctor ~args = ctor_eqs env ~ctor ~result_sort:sort ~v:scrutinee ~args

let arm_eq env ~measure ~ctor ~sort ~v ~args ~extra =
  let c = base ctor in
  match (find env measure, ctor_sig env c sort) with
  | Some m, Some (arg_sorts, _, _) when List.length arg_sorts = List.length args -> measure_eq env m ~c ~s:sort ~arg_sorts ~v ~args ~extra
  | _ -> None

(* ---------- non-negativity ---------- *)

(* An arm body as a term at its generic sorts (the pattern variables' occurrence types). *)
let generic_body env m arm =
  match instance m (sort_of_ty (List.hd m.params)) with
  | Some (_, Int) -> (
      let binders = List.map (fun (x, t) -> (x, sort_of_ty t)) arm.occ in
      let binders = if List.mem_assoc m.pname binders then binders else binders @ [ (m.pname, sort_of_ty (List.hd m.params)) ] in
      let binders = binders @ List.filter_map (fun (k, t) -> if List.mem_assoc k binders then None else Some (k, sort_of_ty t)) m.extras in
      match arm_prop env m arm ~binders ~ret:Int with Some (Eq (Var r, t)) when r = res -> Some t | _ -> None)
  | _ -> None

let solve_nonneg env =
  let bodies = List.map (fun m -> (m, List.map (generic_body env m) m.arms)) env.user in
  List.iter (fun (m, bs) -> m.nonneg <- bs <> [] && List.for_all Option.is_some bs) bodies;
  let ok name = List.exists (fun m -> m.nonneg && m.name = name) (all env) in
  let rec loop () =
    let changed =
      List.fold_left
        (fun ch (m, bs) ->
          if m.nonneg && not (List.for_all (function Some t -> nonneg_term ~ext:(m.extras <> []) ok t | None -> false) bs) then (
            m.nonneg <- false;
            true)
          else ch)
        false bodies
    in
    if changed then loop ()
  in
  loop ()

let make ~measures ?(quants = []) (f : Tast.file) =
  let cs = consts [] f.tops in
  let user = collect ~names:measures ~cnames:(List.map fst cs) [] f.tops in
  let env = { defs = Tydefs.make f; prelude = prelude_measures (); user; consts = cs; gens = []; qnames = Hashtbl.create 4; occs = [] } in
  solve_nonneg env;
  (* the numbered generated measures, before any predicate is parsed *)
  List.iter (fun (g, q) -> add_gen env g q) quants;
  env

let auto_measures env x s =
  List.filter_map
    (fun m ->
      match instance m s with Some (_, Int) when m.nonneg && m.extras = [] -> Some (Ge (Measure (m.name, Int, [ x ]), Num 0)) | _ -> None)
    (all env)

let param_nonneg env name = match List.find_opt (fun m -> m.name = name) (env.user @ env.gens) with Some m -> m.extras <> [] && m.nonneg | None -> false

(* ---------- records ---------- *)

(* The transparent equation of [m] at [x] (of sort [s]) with the extra arguments [extra] for its
   extra parameters (a field variable shadows a parameter of its name). *)
let transparent_one env m x s extra =
  match (m.arms, instance m s) with
  | [ ({ pat = PRecord (fs, _); guarded = false; self = false; _ } as arm) ], Some (sub0, ret) when List.length extra = List.length m.extras ->
      let used = List.filter (fun (_, v, _) -> List.mem_assoc v arm.occ) fs in
      if List.exists (fun (_, _, mut) -> mut) used then None
      else
        let bound = List.map (fun (f, v, _) -> (v, f, fields env s f)) fs in
        if List.exists (fun (_, _, fl) -> fl = None) bound then None
        else
          let shadowed = List.exists (fun (v, _, _) -> v = m.pname) bound in
          let binders = List.map (fun (v, _, fl) -> (v, (Option.get fl).Pred.fsort)) bound in
          let sub = List.map (fun (v, f, fl) -> (v, Field (x, f, (Option.get fl).Pred.fsort))) bound in
          let binders, sub = if shadowed then (binders, sub) else (binders @ [ (m.pname, s) ], sub @ [ (m.pname, x) ]) in
          let ks = List.filter (fun ((k, _), _) -> not (List.mem_assoc k binders)) (List.combine m.extras extra) in
          let binders = binders @ List.map (fun ((k, t), _) -> (k, sort_of_ty_in sub0 t)) ks in
          let sub = sub @ List.map (fun ((k, _), e) -> (k, e)) ks in
          Option.map (subst ((res, Measure (m.name, ret, x :: extra)) :: sub)) (arm_prop env m arm ~binders ~ret)
  | _ -> None

let transparent_eqs env x s = List.filter_map (fun m -> if m.extras = [] then transparent_one env m x s [] else None) (all env)

let transparent_app env ~measure ~sort ~v ~extra =
  match List.find_opt (fun m -> m.name = measure) env.user with
  | Some m when m.extras <> [] -> transparent_one env m v sort extra
  | _ -> None

let holds = function Prop p -> p | t -> Holds t
let field_eq srt a b = if srt = Bool then Iff (holds a, holds b) else Eq (a, b)

(* The immutable, non-float fields of record sort [s], in declaration order, with their sorts. *)
let logic_fields env s =
  let (N (n, args)) = st_of_sort s in
  match Tydefs.find env.defs n with
  | Some { dparams; ddef = `Record fs; _ } when List.length dparams = List.length args ->
      let sub = List.combine dparams args in
      List.filter_map
        (fun (f, t, mut) ->
          let srt = sort_of_ty_in sub t in
          if mut || srt = U "float" then None else Some (f, srt))
        fs
  | _ -> []

let record_construct env ~v ~sort es =
  List.filter_map
    (fun (f, srt) -> Option.map (fun e -> field_eq srt (Field (v, f, srt)) e) (List.assoc_opt f es))
    (logic_fields env sort)

let record_update env ~v ~r ~sort es =
  List.map
    (fun (f, srt) ->
      let rhs = match List.assoc_opt f es with Some e -> e | None -> Field (r, f, srt) in
      field_eq srt (Field (v, f, srt)) rhs)
    (logic_fields env sort)

(* ---------- arm bodies are grammar terms (06 §3 condition 3) ---------- *)

(* No written name contains [%]: a resolved spelling ({!resolved}) or [%res] reads as written
   ({!unpercent}, above). *)

let rec validate_tops env ~names ~cnames mp (ts : Tast.top list) =
  List.concat_map
    (function
      | Tast.TMeasure f -> validate_fn env ~names ~cnames mp f
      | TFn fs -> List.concat_map (fun (f : Tast.fn) -> if List.mem (mp @ [ f.name ]) names then validate_fn env ~names ~cnames mp f else []) fs
      | TModule { name; body; _ } | TFunctor { name; body; _ } -> validate_tops env ~names ~cnames (mp @ [ name ]) body
      | _ -> [])
    ts

and validate_fn env ~names ~cnames mp (f : Tast.fn) =
  match (f.params, f.body.e) with
  | (x, pty) :: extras, Match ({ e = Var { ml; path = []; _ }; _ }, cls) when ml = x ->
      List.concat_map
        (fun (cl : Tast.clause) ->
          let vars = pat_vars cl.pat in
          let ks = List.filter (fun (k, _) -> not (List.mem k (x :: vars))) extras in
          let nm = { measures = names; cnames; locals = (x :: vars) @ List.map fst ks } in
          let occ = ref [] in
          let note (e : Tast.expr) =
            match e.e with
            | Var { ml; path = []; _ } when List.mem ml (x :: vars) && not (List.mem_assoc ml !occ) -> occ := (ml, e.ty) :: !occ
            | _ -> ()
          in
          Option.iter (Infer.iter_expr note) cl.guard;
          Infer.iter_expr note cl.body;
          let binders = List.map (fun (v, t) -> (v, sort_of_ty t)) !occ in
          let binders = if List.mem_assoc x binders then binders else binders @ [ (x, sort_of_ty pty) ] in
          let binders = binders @ List.map (fun (k, t) -> (k, sort_of_ty t)) ks in
          let sc = scope env ~mp ~binders:((res, sort_of_ty f.ret) :: binders) in
          let bad (e : Tast.expr) why =
            Diag.make ~code:"refine/bad-measure" ~span:e.loc ~path:e.path
              ~fixes:[ Measure.hint "write the arm as a predicate-grammar term: arithmetic (a divisor is a literal), measures of the arm's pattern variables, immutable fields" ]
              (let why = unpercent why in
               let n = String.length "predicate grammar" in
               let rec has i = i + n <= String.length why && (String.sub why i n = "predicate grammar" || has (i + 1)) in
               if has 0 then "arm body " ^ why else "arm body is not in the predicate grammar (06 §2.3): " ^ why)
          in
          let one (e : Tast.expr) wrap =
            match quote nm e with
            | None -> [ bad e (Printf.sprintf "`%s` is not a predicate term" (Measure.show e)) ]
            | Some body -> ( match Pred.parse sc (wrap body) with Ok _ -> [] | Error d -> [ bad e d.message ])
          in
          (match cl.guard with Some g -> one g Fun.id | None -> [])
          @ one cl.body (fun body -> list [ ident "="; ident res; body ]))
        cls
  | _ -> []

let validate ~measures (f : Tast.file) =
  let env = make ~measures f in
  validate_tops env ~names:measures ~cnames:(List.map fst env.consts) [] f.tops
