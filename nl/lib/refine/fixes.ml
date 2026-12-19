(* Ranked fixes for refinement diagnostics (spec 06 §10). See the .mli. *)
open Logic

type param = { pname : string; pty : Ty.t; pwritten : Ast.ty; ppath : int list }
type context = { file : string; params : param list; src : string option; rlimit : int }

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

let source_text src (sp : Loc.span) =
  match src with
  | Some s when sp <> Loc.dummy && 0 <= sp.start.off && sp.start.off < sp.stop.off && sp.stop.off <= String.length s ->
      let t = String.sub s sp.start.off (sp.stop.off - sp.start.off) in
      let b = Buffer.create (String.length t) in
      let space = ref false in
      String.iter
        (fun c ->
          if c = ' ' || c = '\n' || c = '\t' || c = '\r' then space := true
          else (
            if !space && Buffer.length b > 0 then Buffer.add_char b ' ';
            space := false;
            Buffer.add_char b c))
        t;
      Some (Buffer.contents b)
  | _ -> None

let nonneg = [ "len"; "alen"; "slen" ]

(* (<> (m x) 0) of a non-negative prelude measure reads (> (m x) 0) *)
let rec positive p =
  match p with
  | Not (Eq ((Measure (m, Int, _) as t), Num 0)) | Not (Eq (Num 0, (Measure (m, Int, _) as t))) when List.mem m nonneg -> Gt (t, Num 0)
  | And ps -> And (List.map positive ps)
  | _ -> p

let over_params (o : Vc.obligation) =
  let eqs =
    List.filter_map
      (function
        | Eq (Var x, t) | PIte (In_range t, Eq (Var x, _), True) when not (List.mem x (vars_of (Eq (t, t)))) -> Some (x, t)
        | _ -> None)
      o.hyps
  in
  let params = List.filter_map (fun (b : Vc.binder) -> if b.source = Vc.Declared then Some b.name else None) o.env_excerpt in
  let defs = List.filter (fun (x, _) -> not (List.mem x params)) (o.defs @ eqs) in
  let rec go k p =
    let p' = subst (List.filter (fun (x, _) -> List.mem x (vars_of p)) defs |> List.sort_uniq (fun (a, _) (b, _) -> compare a b)) p in
    if p' = p || k = 0 then p else go (k - 1) p'
  in
  positive (go 8 o.goal)

let hint ?(cls = Diag.Local) kind title = { Diag.title; applicability = Hint; kind = Some kind; cls; edits = [] }

let noun_of = function
  | Gt (Measure ("len", _, [ Var _ ]), Num 0) -> Some "list"
  | Gt (Measure ("alen", _, [ Var _ ]), Num 0) -> Some "array"
  | Gt (Measure ("slen", _, [ Var _ ]), Num 0) -> Some "string"
  | _ -> None

let head_letter (t : Ty.t) =
  let s = Ty.to_string t in
  let s = if String.length s > 1 && s.[0] = '(' then String.sub s 1 (String.length s - 1) else s in
  if s <> "" && s.[0] >= 'a' && s.[0] <= 'z' then String.make 1 s.[0] else "v"

let strengthen (o : Vc.obligation) ctx goal =
  let names = vars_of goal in
  let ps = List.filter (fun p -> List.mem p.pname names) ctx.params in
  if names = [] || List.length ps <> List.length names then []
  else
    let p = List.nth ps (List.length ps - 1) in
    let title = match noun_of goal with Some n -> "require a non-empty " ^ n | None -> "require " ^ Vc.show goal in
    let replace =
      match p.pwritten with
      | TRefine (v, _, p0) -> Printf.sprintf "{%s : %s | (and %s %s)}" v (Ty.to_string p.pty) (Sexp.to_string p0) (Vc.show (subst [ (p.pname, Var v) ] goal))
      | _ ->
          let b = head_letter p.pty in
          let b = if List.mem b names && b <> p.pname then "v" else b in
          Printf.sprintf "{%s : %s | %s}" b (Ty.to_string p.pty) (Vc.show (subst [ (p.pname, Var b) ] goal))
    in
    ignore o;
    [ { Diag.title; applicability = Maybe; kind = Some "strengthen_precondition"; cls = Local;
        edits = [ Replace { file = ctx.file; path = p.ppath; replace } ] } ]

let negate = function Not p -> p | p -> Not p

let guard (o : Vc.obligation) ctx shown goal =
  let sp, path = o.site in
  match source_text ctx.src sp with
  | Some text when path <> [] ->
      let title = match noun_of goal with Some n -> "return Error on the empty " ^ n | None -> "return Error unless " ^ Vc.show shown in
      [ { Diag.title; applicability = Hint; kind = Some "guard_and_return_result"; cls = Structural;
          edits = [ Replace { file = ctx.file; path; replace = Printf.sprintf "(if %s (Error Empty) (Ok %s))" (Vc.show (negate shown)) text } ] } ]
  | _ -> []

let annotate (o : Vc.obligation) =
  let names = vars_of o.goal in
  match
    List.find_opt (fun (b : Vc.binder) -> b.source = Vc.Inferred && b.refinement = True && List.mem b.name names) o.env_excerpt
  with
  | Some b -> [ hint "annotate_local" (Printf.sprintf "annotate the local `%s` with the refinement it needs" b.shown) ]
  | None -> []

(* The raw applications of parametric measures in a formula (two or more arguments, a non-[%]
   name: no other measure term has more than one argument once the κs are solved). *)
let param_apps p =
  let acc = ref [] in
  let rec term t =
    match t with
    | Measure (m, _, (_ :: _ :: _ as args)) when m <> "" && m.[0] <> '%' -> acc := t :: !acc; List.iter term args
    | Measure (_, _, args) -> List.iter term args
    | Add (a, b) | Sub (a, b) | MulU (a, b) | MulW (a, b) | DivU (a, b) | RemU (a, b) -> term a; term b
    | Neg a | Scale (_, a) | Div (a, _) | Mod (a, _) | Field (a, _, _) -> term a
    | Ite (c, a, b) -> prop c; term a; term b
    | Num _ | Var _ -> ()
    | Prop p -> prop p
  and prop p =
    match p with
    | Holds t | In_range t -> term t
    | Not a -> prop a
    | And ps | Or ps -> List.iter prop ps
    | Imp (a, b) | Iff (a, b) -> prop a; prop b
    | PIte (c, a, b) -> prop c; prop a; prop b
    | Eq (a, b) | Lt (a, b) | Le (a, b) | Gt (a, b) | Ge (a, b) -> term a; term b
    | True | False -> ()
  in
  prop p;
  List.rev !acc

(* A parametric application unfolded when a hypothesis (a Measax instance, 06 §3.1a: an arm or
   transparent equation) has it on its left side. *)
let unfolded (o : Vc.obligation) app = List.exists (function Iff (Holds a, _) | Eq (a, _) -> a = app | _ -> false) o.hyps

(* The measure application of the goal that no hypothesis says more about, and whether it is a
   parametric measure's. [goal] is the displayed goal ({!over_params}); a
   parametric candidate is kept only when some application of that measure in the obligation's own
   goal has no instance (06 §3.1a: "a value nothing is known of"), the instances being stated on
   the raw terms. *)
let unfold_target (o : Vc.obligation) goal =
  let rec apps acc t =
    let add k = if List.exists (fun (m, x, _) -> (m, x) = (fst k, snd k)) acc then acc else acc @ [ (fst k, snd k, false) ] in
    match t with
    | Measure (m, _, [ (Var _ as x) ]) when not (List.mem m nonneg) -> add (m, x)
    | Measure (m, _, (Var _ as x) :: (_ :: _ as ks)) when m <> "" && m.[0] <> '%' ->
        let acc = if List.exists (fun (m', x', _) -> m' = m && x' = x) acc then acc else acc @ [ (m, x, true) ] in
        List.fold_left apps acc ks
    | Measure (_, _, args) -> List.fold_left apps acc args
    | Add (a, b) | Sub (a, b) | MulU (a, b) | MulW (a, b) | DivU (a, b) | RemU (a, b) -> apps (apps acc a) b
    | Neg a | Scale (_, a) | Div (a, _) | Mod (a, _) | Field (a, _, _) -> apps acc a
    | _ -> acc
  and papps acc p =
    match p with
    | Holds t | In_range t -> apps acc t
    | Not a -> papps acc a
    | And ps | Or ps -> List.fold_left papps acc ps
    | Imp (a, b) | Iff (a, b) -> papps (papps acc a) b
    | PIte (c, a, b) -> papps (papps (papps acc c) a) b
    | Eq (a, b) | Lt (a, b) | Le (a, b) | Gt (a, b) | Ge (a, b) -> apps (apps acc a) b
    | True | False -> acc
  in
  let says_more (m, x) h =
    match h with
    | Ge (Measure (m', _, x' :: _), Num 0) | In_range (Measure (m', _, [ x' ])) when m' = m && x' = x -> false
    | Eq (Var _, _) | PIte (In_range _, Eq (Var _, _), True) -> false
    | _ -> List.exists (fun (m', x', _) -> m' = m && x' = x) (papps [] h)
  in
  let open_ m = List.exists (fun a -> match a with Measure (m', _, _) when m' = m -> not (unfolded o a) | _ -> false) (param_apps o.goal) in
  let target =
    List.find_opt (fun (m, x, param) -> (not (List.exists (says_more (m, x)) o.hyps)) && ((not param) || open_ m)) (papps [] goal)
  in
  Option.map (fun (m, x, param) -> ((m, x), param)) target

let unfold (o : Vc.obligation) goal =
  match unfold_target o goal with
  | Some ((m, Var x), _) -> [ hint "match_to_unfold" (Printf.sprintf "match on %s so that %s unfolds" x m) ]
  | _ -> []

let add_measure = hint "add_measure" "only if the needed fact is not expressible with existing measures"
let assert_step shown = hint "add_assert_step" (Printf.sprintf "add (assert %s) before the failing expression" (Vc.show shown))

let fname origin =
  match String.index_opt origin '`' with
  | Some i -> ( match String.index_from_opt origin (i + 1) '`' with Some j -> String.sub origin (i + 1) (j - i - 1) | None -> origin)
  | None -> origin

(* ---- the overflow-only verdict: hints, N left to the author ---- *)

let rec flat_and = function And ps -> List.concat_map flat_and ps | p -> [ p ]

(* every term of the obligation, outermost first *)
let rec subterms t =
  t
  ::
  (match t with
  | Add (a, b) | Sub (a, b) | MulU (a, b) | MulW (a, b) | DivU (a, b) | RemU (a, b) -> subterms a @ subterms b
  | Neg a | Scale (_, a) | Div (a, _) | Mod (a, _) | Field (a, _, _) -> subterms a
  | Measure (_, _, args) -> List.concat_map subterms args
  | Ite (c, a, b) -> psubterms c @ subterms a @ subterms b
  | Prop p -> psubterms p
  | Num _ | Var _ -> [])

and psubterms p =
  match p with
  | True | False -> []
  | Holds t | In_range t -> subterms t
  | Not a -> psubterms a
  | And ps | Or ps -> List.concat_map psubterms ps
  | Imp (a, b) | Iff (a, b) -> psubterms a @ psubterms b
  | PIte (c, a, b) -> psubterms c @ psubterms a @ psubterms b
  | Eq (a, b) | Lt (a, b) | Le (a, b) | Gt (a, b) | Ge (a, b) -> subterms a @ subterms b

let dedup l = List.fold_left (fun acc x -> if List.mem x acc then acc else acc @ [ x ]) [] l

let bound_hint_range = "{x : int | (and (<= 0 x) (<= x N))}"

(* the wrap-only ranking applies to a postcondition or a result refinement only (Vc gives both the code
   refine/postcondition, origin "postcondition of ..") *)
let result_failure (o : Vc.obligation) = o.code = "refine/postcondition"

let bound_result o =
  if result_failure o then
    [ hint "bound_result" (Printf.sprintf "add a bound to the ensures of `%s`, e.g. (<= result N); a bound in the ensures carries through the recursion" (fname o.origin)) ]
  else []

let bound_length ~dp (o : Vc.obligation) ctx =
  let ms = List.filter_map (function Measure (m, _, [ Var x ]) when List.mem m nonneg -> Some (m, x) | _ -> None) (List.concat_map (fun p -> psubterms (dp p)) (o.goal :: o.hyps)) in
  let ms = dedup (List.filter (fun (_, x) -> List.exists (fun (b : Vc.binder) -> b.user && (b.name = x || b.shown = x)) o.env_excerpt) ms) in
  let is_param (_, x) = List.exists (fun p -> p.pname = x) ctx.params in
  match (List.find_opt is_param ms, ms) with
  | Some (m, x), _ | None, (m, x) :: _ ->
      let x = match List.assoc_opt x o.names with Some n -> n | None -> x in
      [ hint "bound_length" (Printf.sprintf "bound the length: (requires (<= (%s %s) N)); the sum of N bounded elements then fits" m x) ]
  | None, [] -> []

(* an int term under a wrapped +, - or * that nothing bounds from above *)
let bound_operand ~dp (o : Vc.obligation) =
  let all = List.concat_map (fun p -> psubterms (dp p)) (o.goal :: o.hyps) in
  let operands =
    List.concat_map (function Add (a, b) | Sub (a, b) | MulU (a, b) | MulW (a, b) -> [ a; b ] | _ -> []) all
    |> List.filter (function Var x -> not (String.contains x '%') | Field (_, _, Int) -> true | _ -> false)
    |> dedup
  in
  let facts = List.concat_map (fun h -> flat_and (dp h)) o.hyps in
  let bounded t = List.exists (function Le (a, _) | Lt (a, _) | Ge (_, a) | Gt (_, a) -> a = t | _ -> false) facts in
  let shown x = match List.find_opt (fun (b : Vc.binder) -> b.name = x) o.env_excerpt with Some b -> b.shown | None -> ( match List.assoc_opt x o.names with Some n -> n | None -> x) in
  List.filter_map
    (fun t ->
      if bounded t then None
      else
        match t with
        | Var x -> Some (hint "bound_operand" (Printf.sprintf "refine `%s` with a range, e.g. %s" (shown x) bound_hint_range))
        | Field (a, f, _) ->
            let ty = match a with Var x -> ( match List.find_opt (fun (b : Vc.binder) -> b.name = x) o.env_excerpt with Some b -> b.ty | None -> "the record") | _ -> "the record" in
            Some (hint "bound_operand" (Printf.sprintf "refine the type of field `%s` of `%s` with a range, e.g. %s" f ty bound_hint_range))
        | _ -> None)
    operands

let rank_base ~dp ~wrap_only (o : Vc.obligation) (v : Solver.verdict) ctx =
  let goal = dp (over_params o) in
  let shown = dp (positive o.goal) in
  match v with
  | Unsat -> []
  | Timeout -> [ assert_step shown; hint "raise_budget" (Printf.sprintf "raise the budget: (budget %d)" (2 * ctx.rlimit)) ]
  | Unknown _ -> [ assert_step shown ]
  | Sat _ -> (
      match o.code with
      | _ when String.ends_with ~suffix:"of / used as a value" o.origin || String.ends_with ~suffix:"of mod used as a value" o.origin ->
          let op = if String.ends_with ~suffix:"of mod used as a value" o.origin then "mod" else "/" in
          [ hint "guard_and_return_result" (Printf.sprintf "wrap the operator in a lambda with a guard: (lambda ((a : int) (d : int)) (if (= d 0) 0 (%s a d)))" op) ]
      | _ when o.origin = "function value" ->
          [ hint "annotate_local" "bind the function to a fn whose signature has the expected refined arrow type, or write it as a lambda here" ]
      | _ when wrap_only && result_failure o -> bound_result o @ bound_length ~dp o ctx @ bound_operand ~dp o @ [ assert_step shown ]
      | "refine/precondition" -> strengthen o ctx goal @ guard o ctx shown goal @ annotate o @ unfold o goal @ [ add_measure ]
      | "refine/postcondition" ->
          [ hint "weaken_postcondition" (Printf.sprintf "weaken the result refinement of `%s`" (fname o.origin)); assert_step shown ]
          @ annotate o @ unfold o goal @ [ add_measure ]
      | "refine/violated" -> strengthen o ctx goal @ [ assert_step shown ] @ annotate o @ unfold o goal @ [ add_measure ]
      (* the call-site non-negativity of the measure (04 §2 rule 2): no synthesized edit, since
         strengthening a parameter with (<= 0 e') would make the call fail its own precondition *)
      | "refine/decreases" when (match o.goal with Le (Num 0, _) -> true | _ -> false) ->
          [ hint "guard_and_return_result"
              "guard the recursive call with a base case, or add a (requires …) under which the measure stays non-negative on this path" ]
      | "refine/decreases" -> strengthen o ctx goal @ [ add_measure ]
      | _ -> unfold o goal @ [ add_measure ])

let folds = [ "List.fold_left"; "List.fold_right"; "Array.fold_left"; "String.fold_left" ]

(* the prelude fold whose result the obligation mentions (the logic has no quantifiers and cannot see
   through it): a binder the goal or its definitions reach that is the result of a fold call *)
let fold_result (o : Vc.obligation) =
  let names = vars_of o.goal @ vars_of (over_params o) in
  List.find_map (fun (b : Vc.binder) -> match b.source with Vc.Callee n when List.mem n folds && List.mem b.name names -> Some n | _ -> None) o.env_excerpt

let rank ?(dp = Fun.id) ?(wrap_only = false) (o : Vc.obligation) (v : Solver.verdict) ctx =
  let base = rank_base ~dp ~wrap_only o v ctx in
  (* a parametric measure unfolds only where its argument's constructor is known: when that is what is
     missing, matching is the fix, ranked first *)
  let base =
    match unfold_target o (dp (over_params o)) with
    | Some (_, true) -> (
        match List.partition (fun (f : Diag.fix) -> f.kind = Some "match_to_unfold") base with
        | (_ :: _ as u), rest -> u @ rest
        | [], _ -> base)
    | _ -> base
  in
  let base =
    match fold_result o with
    | Some n when base <> [] ->
        hint "fold_opaque"
          (Printf.sprintf "the logic does not see through `%s`; write the loop as a structurally recursive `fn` with an `ensures` (or a `measure`)" n)
        :: base
    | _ -> base
  in
  if wrap_only && not (result_failure o) then base @ bound_operand ~dp o else base
