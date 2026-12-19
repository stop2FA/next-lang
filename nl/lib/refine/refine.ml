(* The refinement checker's driver (spec 06 §9, §10). See the .mli. *)
open Logic

type opts = { rlimit : int; cache : bool }

let default_opts = { rlimit = Solver.default_rlimit; cache = true }

(* ---------- atoms and the relevant slice ---------- *)

(* The atoms of a formula: binders, measure applications and field reads, taken whole ([whole]) or
   with the atoms inside them too. In order of first occurrence. *)
let atoms ?(whole = true) props =
  let acc = ref [] in
  let add t = if not (List.mem t !acc) then acc := t :: !acc in
  let rec term t =
    match t with
    | Num _ -> ()
    | Var _ -> add t
    | Measure (_, _, args) -> add t; if not whole then List.iter term args
    | Field (r, _, _) -> add t; if not whole then term r
    | Add (a, b) | Sub (a, b) | MulU (a, b) | MulW (a, b) | DivU (a, b) | RemU (a, b) -> term a; term b
    | Neg a | Scale (_, a) | Div (a, _) | Mod (a, _) -> term a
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

let slice hyps goal =
  let tagged = List.map (fun h -> (h, atoms [ h ])) hyps in
  let rec fix set chosen =
    let chosen', set' =
      List.fold_left
        (fun (chosen, set) (h, ats) ->
          if List.memq h chosen then (chosen, set)
          else if List.exists (fun a -> List.mem a set) ats then (h :: chosen, set @ List.filter (fun a -> not (List.mem a set)) ats)
          else (chosen, set))
        (chosen, set) tagged
    in
    if List.length chosen' = List.length chosen then chosen else fix set' chosen'
  in
  let chosen = fix (atoms [ goal ]) [] in
  List.filter (fun h -> List.memq h chosen) hyps

let shown_hyps sl = List.filter (function In_range _ -> false | _ -> true) sl

(* ---------- readable intermediate values ---------- *)

(* How an obligation is shown: every intermediate value [%k] as its defining term, else as the
   source text of its expression, else as itself (06 §10: messages speak the program's language). *)
type display = { dp : prop -> prop; dt : term -> term }

let raw = { dp = Fun.id; dt = Fun.id }

(* No internal name is ever shown: every binder whose name holds a [%] is shown as
   its defining term, else the source text of its expression (cut at 60 characters), else its name
   as written ([names]: a shadowed [x%2] reads [x], a fresh argument its parameter), else [_]. *)
let rec rename_vars ?(deep = true) f t =
  let r = rename_vars ~deep f and p = rename_vars_prop ~deep f in
  match t with
  | Var x -> Var (f x)
  | Num _ -> t
  | Add (a, b) -> Add (r a, r b)
  | Sub (a, b) -> Sub (r a, r b)
  | MulU (a, b) -> MulU (r a, r b)
  | MulW (a, b) -> MulW (r a, r b)
  | DivU (a, b) -> DivU (r a, r b)
  | RemU (a, b) -> RemU (r a, r b)
  | Neg a -> Neg (r a)
  | Scale (k, a) -> Scale (k, r a)
  | Div (a, k) -> Div (r a, k)
  | Mod (a, k) -> Mod (r a, k)
  | Measure (m, s, args) -> Measure (m, s, if deep then List.map r args else args)
  | Field (a, g, s) -> Field (r a, g, s)
  | Ite (c, a, b) -> Ite (p c, r a, r b)
  | Prop q -> Prop (p q)

and rename_vars_prop ?(deep = true) f q =
  let r = rename_vars ~deep f and p = rename_vars_prop ~deep f in
  match q with
  | True | False -> q
  | Holds t -> Holds (r t)
  | In_range t -> In_range (r t)
  | Not a -> Not (p a)
  | And ps -> And (List.map p ps)
  | Or ps -> Or (List.map p ps)
  | Imp (a, b) -> Imp (p a, p b)
  | Iff (a, b) -> Iff (p a, p b)
  | PIte (c, a, b) -> PIte (p c, p a, p b)
  | Eq (a, b) -> Eq (r a, r b)
  | Lt (a, b) -> Lt (r a, r b)
  | Le (a, b) -> Le (r a, r b)
  | Gt (a, b) -> Gt (r a, r b)
  | Ge (a, b) -> Ge (r a, r b)

let unpercent s = if String.contains s '%' then "_" else s

let display_with ?src ~defs ~srcs ?(names = []) () =
  let text k =
    match Option.bind (List.assoc_opt k srcs) (Fixes.source_text src) with
    | Some s when String.length s <= 60 -> Some (Var s)
    | Some s -> Some (Var (String.sub s 0 57 ^ "…"))
    | None -> None
  in
  let keys = List.sort_uniq compare (List.map fst defs @ List.map fst srcs @ List.map fst names) in
  let sub =
    List.filter_map
      (fun k ->
        if not (String.contains k '%') then None
        else
          match List.assoc_opt k defs with
          | Some t -> Some (k, t)
          | None -> (
              match text k with
              | Some t -> Some (k, t)
              | None -> Option.map (fun n -> (k, Var n)) (List.assoc_opt k names)))
      keys
  in
  let rec fix f k x = let x' = f x in if x' = x || k = 0 then x else fix f (k - 1) x' in
  { dp = (fun p -> rename_vars_prop unpercent (fix (subst sub) 8 p)); dt = (fun t -> rename_vars unpercent (fix (subst_term sub) 8 t)) }

(* whether a printed type has an arrow in it *)
let has_arrow ty =
  let n = String.length ty in
  let rec go i = i + 2 <= n && (String.sub ty i 2 = "->" || go (i + 1)) in
  go 0

(* A binder of function (or container-of-function) type in a goal stands for the result of calling
   it (the arrow-flow check), so it reads as that, not as the function's own name. *)
let display ?src (o : Vc.obligation) =
  let d = display_with ?src ~defs:o.defs ~srcs:o.srcs ~names:o.names () in
  let fns = List.filter_map (fun (b : Vc.binder) -> if has_arrow b.ty then Some b.name else None) o.env_excerpt in
  let rn x = if List.mem x fns then Printf.sprintf "the result of `%s`" x else x in
  if fns = [] then d else { d with dp = (fun p -> rename_vars_prop ~deep:false rn (d.dp p)) }

(* ---------- measure names as the program spells them ---------- *)

let rec rename_term f t =
  let r = rename_term f and p = rename_prop f in
  match t with
  | Num _ | Var _ -> t
  | Add (a, b) -> Add (r a, r b)
  | Sub (a, b) -> Sub (r a, r b)
  | MulU (a, b) -> MulU (r a, r b)
  | MulW (a, b) -> MulW (r a, r b)
  | DivU (a, b) -> DivU (r a, r b)
  | RemU (a, b) -> RemU (r a, r b)
  | Neg a -> Neg (r a)
  | Scale (k, a) -> Scale (k, r a)
  | Div (a, k) -> Div (r a, k)
  | Mod (a, k) -> Mod (r a, k)
  | Measure (m, s, args) -> Measure (f m, s, List.map r args)
  | Field (a, g, s) -> Field (r a, g, s)
  | Ite (c, a, b) -> Ite (p c, r a, r b)
  | Prop q -> Prop (p q)

and rename_prop f q =
  let r = rename_term f and p = rename_prop f in
  match q with
  | True | False -> q
  | Holds t -> Holds (r t)
  | In_range t -> In_range (r t)
  | Not a -> Not (p a)
  | And ps -> And (List.map p ps)
  | Or ps -> Or (List.map p ps)
  | Imp (a, b) -> Imp (p a, p b)
  | Iff (a, b) -> Iff (p a, p b)
  | PIte (c, a, b) -> PIte (p c, p a, p b)
  | Eq (a, b) -> Eq (r a, r b)
  | Lt (a, b) -> Lt (r a, r b)
  | Le (a, b) -> Le (r a, r b)
  | Gt (a, b) -> Gt (r a, r b)
  | Ge (a, b) -> Ge (r a, r b)

(* A module measure [M.m] reads [m] in a diagnostic of a unit whose scope (its enclosing modules and
   the modules opened before it) has [M], when no other measure of the file or the prelude is
   named [m]: the spelling the program uses (06 §13 Example 6: [(quota c2)]). *)
let measure_spelling ~measures ~scope name =
  match List.rev (String.split_on_char '.' name) with
  | bare :: (_ :: _ as rmod) ->
      let m = List.rev rmod in
      let same = List.filter (fun q -> match List.rev q with b :: _ -> b = bare | [] -> false) measures in
      if List.mem m scope && List.length same = 1 && not (List.mem bare [ "len"; "alen"; "slen" ]) then bare else name
  | _ -> name

let respell sp d = match sp with None -> d | Some f -> { dp = (fun p -> rename_prop f (d.dp p)); dt = (fun t -> rename_term f (d.dt t)) }

let trivial = function
  | Eq (a, b) when a = b -> true
  | Iff (a, b) when a = b -> true
  | PIte (_, Eq (a, b), True) when a = b -> true
  | _ -> false

(* ---------- models ---------- *)

let unbar s = let n = String.length s in if n >= 2 && s.[0] = '|' && s.[n - 1] = '|' then String.sub s 1 (n - 2) else s

let is_value v =
  v = "true" || v = "false" || (String.length v > 0 && v.[0] = '<')
  || (match int_of_string_opt v with Some _ -> true | None -> false)

let rec value (model : Solver.model) decls t =
  match t with
  | Num n -> Some (string_of_int n)
  | Var x ->
      let sym = unbar (smt_var x) in
      List.find_map (function Solver.Const { name; value; _ } when unbar name = sym -> Some value | _ -> None) model
  | Measure (m, _, args) -> (
      match List.map (term_sort decls) args with
      | sorts -> app model decls (smt_measure m sorts) args
      | exception Invalid_argument _ -> None)
  | Field (r, f, _) -> ( match term_sort decls r with s -> app model decls (smt_field f s) [ r ] | exception Invalid_argument _ -> None)
  | _ -> None

and app model decls sym args =
  let vs = List.map (value model decls) args in
  if List.exists Option.is_none vs then None
  else
    let vs = List.map Option.get vs in
    let sym = unbar sym in
    List.find_map
      (function
        | Solver.Fn { name; cases; default; _ } when unbar name = sym -> (
            match List.assoc_opt vs cases with Some v -> Some v | None -> if is_value default then Some default else None)
        | _ -> None)
      model

let json_value v =
  match v with
  | "true" -> `Bool true
  | "false" -> `Bool false
  | _ -> ( match int_of_string_opt v with Some n -> `Int n | None -> `String v)

let atom_text ?(d = raw) t = term_to_surface (d.dt t)
let fresh_atom ?(names = []) = function Var x -> String.contains x '%' && not (List.mem_assoc x names) | _ -> false
let int_or_bool decls t = match term_sort decls t with Int | Bool -> true | _ -> false | exception Invalid_argument _ -> false

let model_json ?d (o : Vc.obligation) model sl =
  (* an intermediate value whose wrapping guard is false in the model has no meaning there *)
  let meaningless = function
    | Var k -> ( match List.assoc_opt k o.defs with Some t -> Liquid.eval model o.decls (In_range t) = Some false | None -> false)
    | _ -> false
  in
  let ats = List.filter (fun t -> not (meaningless t)) (atoms ~whole:false (sl @ [ o.goal ])) in
  let entries = List.filter_map (fun t -> Option.map (fun v -> (atom_text ?d t, json_value v)) (value model o.decls t)) ats in
  (* two atoms that read alike (a binder and the one it shadows) keep distinct keys *)
  let seen = Hashtbl.create 8 in
  let entries =
    List.map
      (fun (k, v) ->
        let n = Option.value (Hashtbl.find_opt seen k) ~default:0 + 1 in
        Hashtbl.replace seen k n;
        ((if n = 1 then k else Printf.sprintf "%s (%d)" k n), v))
      entries
  in
  `Assoc (List.sort (fun (a, _) (b, _) -> compare a b) entries)

let summary ?d (o : Vc.obligation) model sl =
  let goal_atoms = atoms [ o.goal ] in
  let pick ats =
    List.filter_map
      (fun t ->
        if fresh_atom ~names:o.names t || not (int_or_bool o.decls t) then None
        else Option.map (fun v -> (atom_text ?d t, v)) (value model o.decls t))
      ats
  in
  (* atoms that read alike (two list-literal intermediates both read `(m _)`) are numbered, as in the model *)
  let pick ats =
    let seen = Hashtbl.create 8 in
    List.map
      (fun (k, v) ->
        let n = Option.value (Hashtbl.find_opt seen k) ~default:0 + 1 in
        Hashtbl.replace seen k n;
        (if n = 1 then k else Printf.sprintf "%s (%d)" k n) ^ "=" ^ v)
      (pick ats)
  in
  match pick (List.filter (fun a -> not (List.mem a goal_atoms)) (atoms sl)) with [] -> pick goal_atoms | l -> l

(* [(may be spurious, over a product)]: the model may be no execution when the slice or the goal has an
   uninterpreted [mul], [mulw], [div] or [rem], or a measure read at two names of one value; the second
   flag says a [mul]/[mulw] is among them *)
let spurious (o : Vc.obligation) sl =
  let props = sl @ [ o.goal ] in
  let uninterpreted = ref false and products = ref false in
  let ms = ref [] in
  let rec term t =
    match t with
    | MulU (a, b) | MulW (a, b) -> uninterpreted := true; products := true; term a; term b
    | DivU (a, b) | RemU (a, b) -> uninterpreted := true; term a; term b
    | Measure (m, _, args) -> List.iter (fun a -> ms := (a, m) :: !ms) args; List.iter term args
    | Add (a, b) | Sub (a, b) -> term a; term b
    | Neg a | Scale (_, a) | Div (a, _) | Mod (a, _) | Field (a, _, _) -> term a
    | Ite (c, a, b) -> prop c; term a; term b
    | Prop p -> prop p
    | Num _ | Var _ -> ()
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
  (!uninterpreted || List.exists (fun (a, m) -> List.exists (fun (b, m') -> a = b && m <> m') !ms) !ms, !products)

let may_be_spurious o sl = fst (spurious o sl)

(* ---------- messages ---------- *)

let starts p s = String.length s >= String.length p && String.sub s 0 (String.length p) = p
let after p s = String.sub s (String.length p) (String.length s - String.length p)

let noun origin =
  if origin = "precondition of argument 2 of / used as a value" then "the divisor of `/` used as a value"
  else if origin = "precondition of argument 2 of mod used as a value" then "the divisor of `mod` used as a value"
  else if origin = "precondition of argument 2 of /" then "the divisor of /"
  else if origin = "precondition of argument 2 of mod" then "the divisor of mod"
  else if starts "precondition of argument " origin then after "precondition of " origin
  else if starts "precondition of " origin then "the requires of " ^ after "precondition of " origin
  else if starts "postcondition of " origin then "the result of " ^ after "postcondition of " origin
  else if starts "decreases " origin then "the decreases measure " ^ after "decreases " origin
  else if starts "write to " origin then "the " ^ origin
  else if origin = "assert" || origin = "unreachable arm" || origin = "annotation" then "the " ^ origin
  else origin

(* When the obligation holds in ℤ and fails only by wrap, [wrap_tail] ends the headline if the
   160-byte cap (10 §1) allows it; otherwise it is a secondary label. *)
let wrap_tail = "holds in \xe2\x84\xa4, fails only because the arithmetic may wrap (06 \xc2\xa72.2)"

let message ?(d = raw) (o : Vc.obligation) (v : Solver.verdict) ~rlimit =
  match v with
  | Timeout -> Printf.sprintf "the solver exhausted its budget (rlimit %d) on %s" rlimit o.origin
  | Unknown r -> Printf.sprintf "the solver returned unknown (%s) on %s" r o.origin
  | Unsat -> Printf.sprintf "%s holds" (Vc.show (d.dp o.goal))
  | Sat _ when o.origin = "function value" ->
      Printf.sprintf "a function value at a polymorphic position is not checked; annotate the arrow type%s" (match o.expected with Some e -> " " ^ e | None -> "")
  | Sat model ->
      let head = Printf.sprintf "cannot show %s for %s" (Vc.show (d.dp o.goal)) (noun o.origin) in
      let sl = slice o.hyps o.goal in
      (* a model over a product may be no execution (2·4 read as 9): the headline names no values then;
         the counterexample, flagged may_be_spurious, still carries them *)
      if snd (spurious o sl) then head
      else ( match summary ~d o model sl with [] -> head | l -> head ^ "; fails for " ^ String.concat ", " l )

let source_text = function Vc.Declared -> "declared" | Inferred -> "inferred" | Callee n -> "callee: " ^ n

let env_json ?(rn = Fun.id) ?(nm = Fun.id) (o : Vc.obligation) sl =
  let used = List.filter_map (function Var x -> Some x | _ -> None) (atoms ~whole:false (sl @ [ o.goal ])) in
  let all = o.env_excerpt in
  let keep =
    if List.length all <= 8 then all
    else
      let rel = List.filter (fun (b : Vc.binder) -> List.mem b.name used) all in
      let rest = List.filter (fun (b : Vc.binder) -> not (List.mem b.name used)) all in
      let chosen = List.filteri (fun i _ -> i < 8) (rel @ rest) in
      List.filter (fun b -> List.memq b chosen) all
  in
  List.map (fun (b : Vc.binder) -> (nm b.name, b.ty, b.span, Some (Vc.show (rn b.refinement)), Some (source_text b.source))) keep

(* related codes (10 §1 [related.see]) *)
let see = function
  | "refine/precondition" -> [ "refine/violated"; "refine/postcondition" ]
  | "refine/postcondition" -> [ "refine/precondition"; "refine/violated" ]
  | "refine/violated" -> [ "refine/precondition"; "refine/postcondition" ]
  | "refine/unreachable" -> [ "refine/violated" ]
  | "refine/decreases" -> [ "total/no-decrease" ]
  | "refine/timeout" -> [ "refine/unproven" ]
  | "refine/unproven" -> [ "refine/timeout" ]
  | _ -> []

(* 06 §10: a precondition the caller could have required of a parameter's length points at the
   parameter's unrefined type. *)
let length_secondary ?src (fixes : Diag.fix list) =
  match (fixes, src) with
  | { kind = Some "strengthen_precondition"; title; edits = [ Replace { file; path; _ } ]; _ } :: _, Some s
    when String.starts_with ~prefix:"require a non-empty " title && path <> [] -> (
      let r = Reader.read_string ~file s in
      let rec at (sx : Sexp.t) p = if sx.path = p then Some sx else match sx.node with List (_, l) -> List.find_map (fun k -> at k p) l | Atom _ -> None in
      let find p = List.find_map (fun (t : Sexp.top) -> at t.form p) r.tops in
      let name_path = List.rev (0 :: List.tl (List.rev path)) in
      match (find path, find name_path) with
      | Some ({ node = Atom _ | List ((Paren | Square), _); _ } as ty), Some { node = Atom (Ident, x); _ } ->
          [ (ty.span, path, x ^ " declared without a length refinement") ]
      | _ -> [])
  | _ -> []

(* What is known of the value, its binder read as written and its refinement through the display;
   an intermediate value's binder reads [v] (its defining term is what the refinement says). *)
let actual_of d (o : Vc.obligation) =
  match o.abinder with
  | None -> o.actual
  | Some b when b.refinement = True -> Some b.ty
  | Some b ->
      let shown = match List.assoc_opt b.name o.names with Some n -> n | None -> if String.contains b.name '%' then "v" else b.name in
      let p = d.dp (subst [ (b.name, Var shown) ] b.refinement) in
      Some (Printf.sprintf "{%s : %s | %s}" shown b.ty (Vc.show p))

(* The generated measures an obligation applies, in numbering order, as the
   obligation JSON's [defs] entries ["%forall_1 = (forall ((x : T)) l p)"]. *)
let quant_defs lift (o : Vc.obligation) =
  match Lift.quantifiers lift with
  | [] -> []
  | qs ->
      let used = ref [] in
      List.iter (fun p -> ignore (rename_measures (fun m -> used := m :: !used; m) p)) (o.goal :: o.hyps);
      List.filter_map (fun (g, w) -> if List.mem g !used then Some (g ^ " = " ^ Lift.unpercent (Sexp.to_string w)) else None) qs

let diagnostic ?src ?fixes ?spell ?lift ?(z_verdict = Solver.Unknown "not run") ?(mul_instances = 0) ?(measure_instances = 0) (o : Vc.obligation) (v : Solver.verdict) ~rlimit =
  match v with
  | Unsat -> None
  | _ ->
      let d = respell spell (display ?src o) in
      (* a generated measure reads as the sugar it came from, after every other renaming *)
      let d = match lift with Some l -> { dp = (fun p -> Lift.sugar l (d.dp p)); dt = (fun t -> Lift.sugar_t l (d.dt t)) } | None -> d in
      let sl = slice o.hyps o.goal in
      let wrap_only = (match (v, z_verdict) with Sat _, Solver.Unsat -> true | _ -> false) && o.origin <> "function value" in
      let code = match v with Timeout -> "refine/timeout" | Unknown _ -> "refine/unproven" | _ -> o.code in
      let shown = List.filter (fun h -> not (trivial h)) (List.map d.dp (shown_hyps sl)) in
      let obligation =
        `Assoc
          ([ ("origin", `String o.origin);
            ("hypotheses", `List (List.map (fun h -> `String (Logic.to_obligation h)) shown));
            ("goal", `String (Logic.to_obligation (d.dp o.goal))); ("solver", `String "z3");
            ("verdict", `String (match v with Sat _ -> "sat-negation" | _ -> "unknown")); ("rlimit", `Int rlimit) ]
          @ (if mul_instances > 0 then [ ("mul_instances", `Int mul_instances) ] else [])
          @ (if measure_instances > 0 then [ ("measure_instances", `Int measure_instances) ] else [])
          @ (match v with Sat _ -> [ ("wrap_only", `Bool wrap_only) ] | _ -> [])
          @ match Option.map (fun l -> quant_defs l o) lift with Some (_ :: _ as ds) -> [ ("defs", `List (List.map (fun s -> `String s) ds)) ] | _ -> [])
      in
      let counterexample =
        match v with
        | Sat model -> Some (`Assoc [ ("model", model_json ~d o model sl); ("may_be_spurious", `Bool (may_be_spurious o sl)) ])
        | _ -> None
      in
      let fixes = match fixes with Some ctx -> Fixes.rank ~dp:d.dp ~wrap_only o v { ctx with Fixes.rlimit } | None -> [] in
      let msg = message ~d o v ~rlimit in
      let msg, wrap_secondary =
        if not wrap_only then (msg, [])
        else if String.length msg + 2 + String.length wrap_tail <= 160 then (msg ^ "; " ^ wrap_tail, [])
        else (msg, [ (o.span, o.path, wrap_tail) ])
      in
      Some
        (Diag.make ~code ~span:o.span ~path:o.path ~secondary:((if code = "refine/precondition" then length_secondary ?src fixes else []) @ wrap_secondary) ?expected:o.expected ?actual:(actual_of d o) ~env:(env_json ~rn:d.dp ~nm:(fun x -> term_to_string (d.dt (Var x))) o sl) ~see:(see code) ~obligation
           ?counterexample ~fixes msg)

(* ---------- the file ---------- *)

let rec measure_names mp (ts : Tast.top list) =
  List.concat_map
    (function
      | Tast.TMeasure f -> [ mp @ [ f.name ] ]
      | TModule { name; body; _ } | TFunctor { name; body; _ } -> measure_names (mp @ [ name ]) body
      | _ -> [])
    ts

let bool_ty = Ast.TName ([], "bool", [])

(* A unit of checking (06 §4.4): its obligations, its κs, its budget, its parameters (for fixes) and
   the modules whose measures it spells unqualified ({!measure_spelling}). *)
type unit_ = { obs : Vc.obligation list; ks : Vc.kconstraint list; budget : int option; params : Fixes.param list; scope : string list list; mp : string list }

let fn_params (f : Tast.fn) =
  (* the fn's node: its body's path without the body's own index *)
  match List.rev f.body.path with
  | _ :: rtop when List.length f.params = List.length f.rparams ->
      let top = List.rev rtop in
      List.mapi (fun i ((n, t), w) -> { Fixes.pname = n; pty = t; pwritten = w; ppath = top @ [ 2; i; 2 ] }) (List.combine f.params f.rparams)
  | _ -> []

(* [opens]: the modules opened so far in the enclosing scopes, as written and as read from [mp]. *)
let rec units ?(opens = []) ctx mp (ts : Tast.top list) =
  let prefixes = List.init (List.length mp + 1) (fun k -> List.filteri (fun i _ -> i < k) mp) in
  let _, us =
    List.fold_left
      (fun (opens, acc) t ->
        let scope = prefixes @ opens in
        let one obs ks budget params = { obs; ks; budget; params; scope; mp } in
        match (t : Tast.top) with
        | TOpen (p, _) -> (opens @ List.map (fun q -> q @ p) prefixes, acc)
        | TFn fs ->
            ( opens,
              acc
              @ List.map
                  (fun (f : Tast.fn) ->
                    let obs, ks = Vc.check_fn ctx ~mp ~group:fs f in
                    one obs ks (List.find_map (function Ast.Budget n -> Some n | _ -> None) f.attrs) (fn_params f))
                  fs )
        | TMeasure f ->
            (* a measure is executable code (06 §3.4): its built-in obligations are proved like a fn's *)
            let obs, ks = Vc.check_fn ctx ~mp ~group:[ f ] f in
            (opens, acc @ [ one obs ks None (fn_params f) ])
        | TVal { name; rty; body; _ } -> let obs, ks = Vc.check_val ctx ~mp ~name rty body in (opens, acc @ [ one obs ks None [] ])
        | TTest (name, body) | TTestIo (name, body) ->
            let obs, ks = Vc.check_val ctx ~mp ~name bool_ty body in
            (opens, acc @ [ one obs ks None [] ])
        | TProperty { name; binds; body; _ } ->
            let obs, ks = Vc.check_property ctx ~mp ~name binds body in
            (opens, acc @ [ one obs ks None [] ])
        | (TModule { name; body; _ } | TFunctor { name; body; _ }) as t ->
            (opens, acc @ units ~opens ctx (mp @ [ name ]) body @ boundary ~scope ~mp (Vc.check_sig ctx ~mp t))
        | TModuleApp _ as t -> (opens, acc @ boundary ~scope ~mp (Vc.check_sig ctx ~mp t))
        | _ -> (opens, acc))
      (opens, []) ts
  in
  us

(* The boundary obligations of a module, functor or functor application (06 §7.5): one unit. *)
and boundary ~scope ~mp = function [] -> [] | obs -> [ { obs; ks = []; budget = None; params = []; scope; mp } ]

(* The parametric-measure instances of an obligation written in module [mp],
   then the facts of the field reads they introduce; the count is that of the instances. *)
let measax ctx ~mp cfacts decls hyps goal =
  let is = Measax.instances (Vc.lift ctx) ~mp ~abstract:(Vc.abstract ctx) ~decls cfacts hyps goal in
  (is, is @ Vc.read_facts ctx ~decls ~known:(hyps @ [ goal ]) is)

(* The file's units with the context they were generated in. A file whose walk lowers a quantifier
   is walked again with the generated measures numbered in source order
   ({!Vc.quant_numbering}), so no name depends on the order of the walk; any other file is walked
   once. *)
let walk ~measures ?quants (file : Tast.file) =
  let ctx = Vc.make ~measures ?quants file in
  Vc.check_nli ctx file;
  Vc.gadt_decl_checks ctx file;
  let us = units ctx [] file.tops @ boundary ~scope:[ [] ] ~mp:[] (Vc.check_file_sig ctx file) in
  (ctx, us)

let walked ~measures (file : Tast.file) =
  let ((ctx, _) as first) = walk ~measures file in
  match Vc.quant_numbering ctx file with [] -> first | quants -> walk ~measures ~quants file

let scoped target f = match target with Some t -> Target.with_target t f | None -> f ()

let check_file ?measures ?src ?target solver opts (file : Tast.file) =
  scoped target @@ fun () ->
  match solver with
  | None ->
      [ Diag.make ~code:"refine/solver-missing" ~span:Loc.dummy ~path:[] "z3 was not found on PATH; install Z3 4.13.3 or pass --no-refine" ]
  | Some s ->
      let measures = match measures with Some m -> m | None -> measure_names [] file.tops in
      let ctx, us = walked ~measures file in
      let decided =
        List.concat_map
          (fun u ->
            (* the κs first (06 §4.3), then the obligations with their solutions *)
            let rlimit = Option.value u.budget ~default:opts.rlimit in
            let sol, _ = Liquid.solve s ~cache:opts.cache ~measax:(fun cf decls hyps goal -> snd (measax ctx ~mp:u.mp cf decls hyps goal)) ~rlimit u.ks in
            List.filter_map
              (fun (o : Vc.obligation) ->
                let o = Liquid.apply sol o in
                (* the ground multiplication instances are hypotheses like any other, so the
                   script (and its cache key), the ℤ-check and the diagnostic's hypotheses all see them *)
                (* the parametric-measure instances likewise, before Mulax, which
                   scans them too *)
                let measure_instances, mx = measax ctx ~mp:u.mp o.cfacts o.decls o.hyps o.goal in
                let o = { o with hyps = o.hyps @ mx } in
                let mul_instances = Mulax.instances o.hyps o.goal in
                let o = { o with hyps = o.hyps @ mul_instances } in
                let rlimit = Option.value o.budget ~default:opts.rlimit in
                (* the obligation, or with [~z:true] its ℤ-check (06 §9) *)
                let decide ~z =
                  match Logic.to_smt ~model:false ~z o.decls o.hyps o.goal with
                  | script -> Ok (Solver.check s ~cache:opts.cache ~rlimit ~script ())
                  | exception Invalid_argument m -> Error m
                in
                let verdict = match decide ~z:false with Ok v -> v | Error m -> Unknown m in
                (* a function value's failure is never wrap_only, so its ℤ-check is not run *)
                let z_verdict =
                  match verdict with Sat _ when o.origin <> "function value" -> Result.to_option (decide ~z:true) | _ -> None
                in
                let fixes = { Fixes.file = o.span.file; params = u.params; src; rlimit } in
                diagnostic ?src ~fixes ~spell:(measure_spelling ~measures ~scope:u.scope) ~lift:(Vc.lift ctx) ?z_verdict ~mul_instances:(List.length mul_instances) ~measure_instances:(List.length measure_instances) o verdict ~rlimit)
              u.obs)
          us
      in
      Vc.errors ctx @ decided

(* ---------- nl type --node (10 §3) ---------- *)

let refinement_at ?measures ?src ?target opts (file : Tast.file) path =
  scoped target @@ fun () ->
  let measures = match measures with Some m -> m | None -> measure_names [] file.tops in
  let quants = Vc.quant_numbering (fst (walk ~measures file)) file in
  let ctx = Vc.make ~measures ~quants file in
  let p = { Vc.ptarget = path; phit = None; pks = None; pdefs = []; psrcs = []; pnames = [] } in
  Vc.probe := Some p;
  Fun.protect ~finally:(fun () -> Vc.probe := None) (fun () -> ignore (units ctx [] file.tops));
  match p.phit with
  | None -> None
  | Some b ->
      let solved =
        if not (Liquid.has_kappa b.refinement) then b.refinement
        else
          match Solver.start () with
          | Error `Missing -> Liquid.resolve Liquid.none b.refinement
          | Ok s ->
              Fun.protect ~finally:(fun () -> Solver.stop s) (fun () ->
                  (* an undetected version keys nothing the memo can trust *)
                  if Solver.version s = "unknown" then State.uncacheable := true;
                  let sol, _ = Liquid.solve s ~cache:opts.cache ~rlimit:opts.rlimit (Option.value p.pks ~default:[]) in
                  Liquid.resolve sol b.refinement)
      in
      let rec flat = function
        | Logic.And ps -> List.concat_map flat ps
        | Logic.True -> []
        | q -> [ q ]
      in
      let d = display_with ?src ~defs:p.pdefs ~srcs:p.psrcs ~names:p.pnames () in
      match flat (Lift.sugar (Vc.lift ctx) (d.dp solved)) with
      | [] -> None
      | qs ->
          let name = match List.assoc_opt b.name p.pnames with Some n -> n | None -> b.name in
          Some (Vc.actual_text { b with name; refinement = (match qs with [ q ] -> q | qs -> And qs) })
