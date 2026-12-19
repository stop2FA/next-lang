(* Measure validity (06 §3). Purely syntactic over the typed body; the type checker has already
   made the match exhaustive (total/nonexhaustive) and the types agree. *)

let hint title = { Diag.title; applicability = Hint; kind = None; cls = Local; edits = [] }

let bad ?(fix = "restructure as a single structural match on the one parameter, recursing on its pattern variables")
    ~(loc : Loc.span) ~path msg =
  Diag.make ~code:"refine/bad-measure" ~span:loc ~path ~fixes:[ hint fix ] msg

(* The measure form's path: the body is its last child. *)
let form_path (e : Tast.expr) = match List.rev e.path with _ :: r -> List.rev r | [] -> []

let rec pat_vars : Tast.pat -> string list = function
  | PWild | PLit _ -> []
  | PVar x -> [ x ]
  | PCtor (_, ps, _, _, _) | PList ps | PTuple ps | POr ps -> List.concat_map pat_vars ps
  | PCons (a, b) -> pat_vars a @ pat_vars b
  | PRecord (fs, _) -> List.map (fun (_, v, _) -> v) fs
  | PAs (p, x) -> pat_vars p @ [ x ]

(* int, bool, or an uninterpreted sort: a declared type, string, char, list, array. *)
let sort_ok (t : Ty.t) =
  match Ty.repr t with
  | Ty.TCon _ -> not (Ty.equal t Ty.float_ || Ty.equal t Ty.unit_)
  | TVar _ | TArrow _ | TTuple _ | TRow _ -> false

(* The argument as written, for the message. *)
let rec show (e : Tast.expr) =
  let app h xs = "(" ^ String.concat " " (h :: List.map show xs) ^ ")" in
  match e.e with
  | Var { ml; _ } -> ml
  | Lit (LInt n) -> string_of_int n
  | Lit (LBool b) -> string_of_bool b
  | Lit (LString s) -> Printf.sprintf "%S" s
  | Ctor { ml; args = []; _ } -> ml
  | Ctor { ml; args; _ } -> app ml args
  | App (g, xs) -> app (show g) xs
  | Tuple xs -> app "tuple" xs
  | List xs -> "[" ^ String.concat " " (List.map show xs) ^ "]"
  | Deref x -> app "deref" [ x ]
  | Field (x, f, _, _) -> app "." [ x; { e with e = Var { ml = f; path = []; pure = true; def = None; nli = None; lemma = false } } ]
  | _ -> "…"

(* ---------- names in arm bodies (shared with Lift) ---------- *)

(* The prelude functions an arm body may call: the predicate grammar's operators and the
   logic-transparent functions. A prelude value's [ml] is its dotted path ([Iarray.length]'s is its shim). *)
let prelude_ops = [ "+"; "-"; "*"; "/"; "mod"; "neg"; "="; "<>"; "<"; "<="; ">"; ">="; "and"; "or"; "not"; "=>"; "<=>" ]
let transparent = [ "List.length"; "Array.length"; "Nl_rt.Iarray.length"; "String.length"; "Int.abs"; "Int.max"; "Int.min" ]
let reserved = [ "len"; "alen"; "slen" ]

(* Every top-level value of the file by qualified path: fns, measures and vals, module and functor
   bodies included. *)
let rec values mp (ts : Tast.top list) =
  List.concat_map
    (function
      | Tast.TFn fs -> List.map (fun (f : Tast.fn) -> mp @ [ f.name ]) fs
      | TMeasure f -> [ mp @ [ f.name ] ]
      | TVal { name; _ } -> [ mp @ [ name ] ]
      | TModule { name; body; _ } | TFunctor { name; body; _ } -> values (mp @ [ name ]) body
      | _ -> [])
    ts

type name = Local | Top of string list | Prelude | Unknown

(* What the variable [q.m] denotes, from Infer's resolution [def] ({!Tast.Var}'s [def]: the
   top-level user value it names, positionally, opens included): that value; else one of [locals]
   (the arm's pattern variables and the parameter); else a prelude grammar value; else [Unknown].
   Nothing is re-resolved by spelling. *)
let binding ~locals def q m =
  match def with
  | Some p -> Top p
  | None ->
      if q = [] && List.mem m locals then Local
      else if (q = [] && List.mem m prelude_ops) || List.mem m transparent then Prelude
      else Unknown

(* An application head: a declared measure (its qualified name), a prelude grammar function, or
   anything else. *)
let head ~names ~locals def q m =
  match binding ~locals def q m with
  | Top p when List.mem p names -> `Measure p
  | Prelude -> `Prelude
  | _ -> `Other

let rec mutable_reads : Tast.pat -> string list = function
  | PWild | PLit _ | PVar _ -> []
  | PCtor (_, ps, _, _, _) | PList ps | PTuple ps | POr ps -> List.concat_map mutable_reads ps
  | PCons (a, b) -> mutable_reads a @ mutable_reads b
  | PRecord (fs, _) -> List.filter_map (fun (f, _, m) -> if m then Some f else None) fs
  | PAs (p, _) -> mutable_reads p

(* A measure is a pure function of its argument's value (06 §3.3, §7.6): an arm that reads a mutable
   field, by a record pattern or by [(. x f)] at any depth, is rejected. *)
let mutable_msg f = Printf.sprintf "arm reads mutable field `%s`" f
let mutable_fix = "a measure reads only immutable fields: a mutable field's contents may change between two calls"

let pass_msg m = Printf.sprintf "recursive application of `%s` must pass its extra parameters unchanged" m
let pass_fix = "pass the measure's extra parameters through unchanged, in order: (m t k1 .. kn)"

(* [arity q]: the number of extra parameters of measure [q] (0 for an unparametric one); [self] the
   measure being checked, [extras] its extra parameters. *)
let check_arm ~names ~arity ~self ~param ~extras (cl : Tast.clause) =
  let vars = pat_vars cl.pat in
  let locals = (param :: vars) @ extras in
  let out = ref (List.map (fun f -> bad ~fix:mutable_fix ~loc:cl.body.loc ~path:cl.body.path (mutable_msg f)) (List.sort_uniq compare (mutable_reads cl.pat))) in
  let visit (e : Tast.expr) =
    match e.e with
    | Field (_, f, true, _) -> out := bad ~fix:mutable_fix ~loc:e.loc ~path:e.path (mutable_msg f) :: !out
    | App ({ e = Var { ml = m; path = q; def; _ }; _ }, args) when (match head ~names ~locals def q m with `Measure _ -> true | _ -> false) ->
        let p = match head ~names ~locals def q m with `Measure p -> p | _ -> [] in
        let pattern_var (a : Tast.expr) =
          match a.e with
          | Var { ml = x; path = []; _ } when List.mem x vars -> ()
          | _ ->
              out :=
                bad ~loc:a.loc ~path:a.path
                  (Printf.sprintf "arm applies `%s` to `%s`, which is not a pattern variable of this arm" m (show a))
                :: !out
        in
        if arity p = 0 then List.iter pattern_var args
        else (
          (match args with a :: _ -> pattern_var a | [] -> ());
          (* the recursion passes k1 .. kn as written, so every unfolding is ground; another
             parametric measure takes any arm-grammar term ({!Lift.validate}) *)
          if p = self then
            let passed =
              match args with
              | _ :: ks ->
                  List.length ks = List.length extras
                  && List.for_all2
                       (fun (a : Tast.expr) k -> match a.e with Var { ml; path = []; def = None; _ } -> ml = k && not (List.mem k vars) | _ -> false)
                       ks extras
              | [] -> false
            in
            if not passed then out := bad ~fix:pass_fix ~loc:e.loc ~path:e.path (pass_msg m) :: !out)
    | App ({ e = Var { ml = m; path = q; def; _ }; _ }, _) when head ~names ~locals def q m = `Other ->
        out := bad ~fix:"a measure arm applies only measures and the predicate grammar's operators" ~loc:e.loc ~path:e.path (Printf.sprintf "arm calls `%s`, which is not a measure" (if q = [] || String.contains m '.' then m else String.concat "." (q @ [ m ]))) :: !out
    | App (g, _) when (match g.e with Var _ -> false | _ -> true) ->
        out := bad ~fix:"a measure arm applies only measures and the predicate grammar's operators" ~loc:e.loc ~path:e.path (Printf.sprintf "arm calls `%s`, which is not a measure" (show g)) :: !out
    | _ -> ()
  in
  Option.iter (Infer.iter_expr visit) cl.guard;
  Infer.iter_expr visit cl.body;
  List.rev !out

(* 06 §3 condition 1: the parameter's type is a variant, a record or a list. *)
let param_ok defs (t : Ty.t) =
  match Ty.repr t with
  | TCon ({ modpath = []; name = "list" }, _) -> true
  | TCon (p, _) when Ty.is_abstract p -> false
  | TCon (p, _) -> ( match Tydefs.find defs (Ty.path_to_string p) with Some { ddef = `Variant _ | `Record _; _ } -> true | _ -> false)
  | _ -> false

(* A GADT parameter type (measures over GADT types are not supported in v0). *)
let is_gadt defs (t : Ty.t) =
  match Ty.repr t with
  | TCon (p, _) when not (Ty.is_abstract p) -> ( match Tydefs.find defs (Ty.path_to_string p) with Some { ddef = `Gadt _; _ } -> true | _ -> false)
  | _ -> false

(* An extra parameter: [int], [bool], or a declared non-GADT type, ground. *)
let extra_ok defs (t : Ty.t) =
  let rec ground (t : Ty.t) =
    match Ty.repr t with TCon (_, ts) -> List.for_all ground ts | TTuple ts -> List.for_all ground ts | _ -> false
  in
  ground t
  &&
  match Ty.repr t with
  | _ when Ty.equal t Ty.int_ || Ty.equal t Ty.bool_ -> true
  | TCon ({ modpath = []; name = "list" }, _) -> false
  | TCon (p, _) when Ty.is_abstract p -> false
  | TCon (p, _) -> ( match Tydefs.find defs (Ty.path_to_string p) with Some { ddef = `Variant _ | `Record _ | `Abstract; _ } -> true | _ -> false)
  | _ -> false

let first_fix = "make the matched structure (a variant, record or list) the first parameter; scalar extras follow it"
let extra_fix = "an extra parameter is a scalar the arms compare against: int, bool or a declared type"

let rec check_fn ~defs ~names ~arity ~mp (f : Tast.fn) =
  let loc = f.body.loc and path = form_path f.body in
  let reserved_ =
    if mp = [] && List.mem f.name reserved then
      [ bad ~fix:"rename the measure: len, alen and slen are the prelude measures" ~loc ~path (Printf.sprintf "measure name `%s` is reserved for the prelude measure" f.name) ]
    else []
  in
  reserved_
  @
  match f.params with
  | [ (x, pty) ] -> one ~defs ~names ~arity ~self:(mp @ [ f.name ]) f x pty []
  | (x, pty) :: extras when extras <> [] ->
      if is_gadt defs pty then [ bad ~fix:"state the fact as a refinement of a function over the GADT instead" ~loc ~path "measures over GADT types are not supported in v0" ]
      else if not (param_ok defs pty) then [ bad ~fix:first_fix ~loc ~path "a measure's first parameter must be a variant, record or list" ]
      else
        let sorts =
          List.filter_map
            (fun (k, t) -> if extra_ok defs t then None else Some (bad ~fix:extra_fix ~loc ~path (Printf.sprintf "extra measure parameter `%s` must be `int`, `bool` or a declared type" k)))
            extras
        in
        sorts @ one ~defs ~names ~arity ~self:(mp @ [ f.name ]) f x pty (List.map fst extras)
  | _ -> [ bad ~fix:first_fix ~loc ~path "a measure's first parameter must be a variant, record or list" ]

and one ~defs ~names ~arity ~self (f : Tast.fn) x pty extras =
  let loc = f.body.loc and path = form_path f.body in
      let kind =
        if param_ok defs pty then []
        else if is_gadt defs pty then [ bad ~fix:"state the fact as a refinement of a function over the GADT instead" ~loc ~path "measures over GADT types are not supported in v0" ]
        else [ bad ~loc ~path (Printf.sprintf "the parameter's type `%s` is not a variant, a record or a list" (Ty.to_string pty)) ]
      in
      let shape =
        match f.body.e with
        | Match ({ e = Var { ml; path = []; _ }; _ }, cls) when ml = x -> List.concat_map (check_arm ~names ~arity ~self ~param:x ~extras) cls
        | _ -> [ bad ~loc:f.body.loc ~path:f.body.path "a measure body is a single match on its parameter" ]
      in
      kind @ shape
      @ if sort_ok f.ret then [] else [ bad ~loc ~path "result sort must be int, bool or a declared type" ]

let rec tops ~defs ~names ~arity ~mp (ts : Tast.top list) =
  List.concat_map
    (function
      | Tast.TMeasure f -> check_fn ~defs ~names ~arity ~mp f
      | TFn fs ->
          List.concat_map (fun (f : Tast.fn) -> if List.mem (mp @ [ f.name ]) names then check_fn ~defs ~names ~arity ~mp f else []) fs
      | TModule { name; body; _ } | TFunctor { name; body; _ } -> tops ~defs ~names ~arity ~mp:(mp @ [ name ]) body
      | _ -> [])
    ts

(* Every measure of the file by qualified path, with its number of extra parameters. *)
let rec arities ~names mp (ts : Tast.top list) =
  List.concat_map
    (function
      | Tast.TMeasure f -> [ (mp @ [ f.name ], max 0 (List.length f.params - 1)) ]
      | TFn fs -> List.filter_map (fun (f : Tast.fn) -> if List.mem (mp @ [ f.name ]) names then Some (mp @ [ f.name ], max 0 (List.length f.params - 1)) else None) fs
      | TModule { name; body; _ } | TFunctor { name; body; _ } -> arities ~names (mp @ [ name ]) body
      | _ -> [])
    ts

let validate ~measures (f : Tast.file) =
  let ar = arities ~names:measures [] f.tops in
  let arity q = Option.value (List.assoc_opt q ar) ~default:0 in
  tops ~defs:(Tydefs.make f) ~names:measures ~arity ~mp:[] f.tops
