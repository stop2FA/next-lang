(* Liquid inference (spec 06 §4.3). See the .mli. *)
open Logic

type stats = { kappas : int; candidates : int; qmax : int; steps : int; passes : int; queries : int }

(* κ -> (its constraint, its current conjunction) *)
type solution = (string * (Vc.kconstraint * prop list)) list

let max_instances = 64

(* ---------- Q ---------- *)

type op = OEq | ONe | OLt | OLe | OGt | OGe

let ops_of = function Int -> [ OEq; ONe; OLt; OLe; OGt; OGe ] | _ -> [ OEq; ONe ]
let holds = function Prop p -> p | t -> Holds t

let rel s op a b =
  if s = Bool then match op with OEq -> Iff (holds a, holds b) | _ -> Not (Iff (holds a, holds b))
  else match op with OEq -> Eq (a, b) | ONe -> Not (Eq (a, b)) | OLt -> Lt (a, b) | OLe -> Le (a, b) | OGt -> Gt (a, b) | OGe -> Ge (a, b)

(* [Holds (Prop p)] (a bool value put for a bool variable) is [p]. *)
let rec norm p =
  match p with
  | Holds (Prop q) -> norm q
  | Not a -> Not (norm a)
  | And ps -> And (List.map norm ps)
  | Or ps -> Or (List.map norm ps)
  | Imp (a, b) -> Imp (norm a, norm b)
  | Iff (a, b) -> Iff (norm a, norm b)
  | PIte (c, a, b) -> PIte (norm c, norm a, norm b)
  | _ -> p

let dedupe l = List.rev (List.fold_left (fun acc x -> if x = True || List.mem x acc then acc else x :: acc) [] l)

(* Every assignment of a choice to each variable, in lexicographic order, at most [max_instances]. *)
let assignments (choices : (string * term list) list) =
  let n = ref 0 in
  let rec go acc = function
    | [] -> if !n < max_instances then (incr n; [ List.rev acc ]) else []
    | (x, cs) :: rest -> List.concat_map (fun c -> if !n >= max_instances then [] else go ((x, c) :: acc) rest) cs
  in
  go [] choices

let instantiate (k : Vc.kconstraint) (t : Vc.template) =
  let v = Var k.kbinder in
  let binders s = List.filter_map (fun (y, s') -> if s' = s then Some (Var y) else None) k.kscope in
  match t.tvalue with
  | Some y -> (
      match List.assoc_opt y t.tvars with
      | Some s when s = k.ksort ->
          let others = List.filter (fun (x, _) -> x <> y) t.tvars in
          List.map
            (fun a -> norm (subst ((y, v) :: a) t.tprop))
            (assignments (List.map (fun (x, s) -> (x, binders s)) others))
      | _ -> [])
  | None ->
      let choices = List.map (fun (x, s) -> (x, (if s = k.ksort then [ v ] else []) @ binders s)) t.tvars in
      List.filter_map
        (fun a -> if List.exists (fun (_, c) -> c = v) a then Some (norm (subst a t.tprop)) else None)
        (assignments choices)

let candidates (k : Vc.kconstraint) =
  let v = Var k.kbinder and s = k.ksort in
  let same = List.filter_map (fun (x, s') -> if s' = s then Some (Var x) else None) k.kscope in
  let vs_binders = List.concat_map (fun x -> List.map (fun op -> rel s op v x) (ops_of s)) same in
  let vs_consts = if s = Int then List.concat_map (fun n -> List.map (fun op -> rel Int op v (Num n)) (ops_of Int)) [ 0; 1 ] else [] in
  let measures =
    List.concat_map
      (fun (m, r) -> List.concat_map (fun x -> List.map (fun op -> rel r op (Measure (m, r, [ v ])) (Measure (m, r, [ x ]))) (ops_of r)) same)
      k.kmeasures
  in
  dedupe (vs_binders @ vs_consts @ measures @ List.concat_map (instantiate k) k.ktemplates)

(* ---------- κ applications ---------- *)

let inst_of (k : Vc.kconstraint) qs args =
  let formals = k.kbinder :: List.map fst k.kformals in
  if List.length formals <> List.length args then True
  else match qs with [] -> True | _ -> norm (subst (List.combine formals args) (match qs with [ q ] -> q | _ -> And qs))

let rec resolve_with (find : string -> (Vc.kconstraint * prop list) option) p =
  let r = resolve_with find in
  match Vc.kapp_view p with
  | Some (kv, args) -> ( match find kv with Some (k, qs) -> inst_of k qs args | None -> True)
  | None -> (
      match p with
      | Not a -> Not (r a)
      | And ps -> And (List.map r ps)
      | Or ps -> Or (List.map r ps)
      | Imp (a, b) -> Imp (r a, r b)
      | Iff (a, b) -> Iff (r a, r b)
      | PIte (c, a, b) -> PIte (r c, r a, r b)
      | _ -> p)

let resolve (sol : solution) = resolve_with (fun kv -> List.assoc_opt kv sol)
let refinement (sol : solution) kv = match List.assoc_opt kv sol with Some (_, qs) -> (match qs with [] -> True | [ q ] -> q | _ -> And qs) | None -> True

(* ---------- evaluation in a model (Houdini pruning) ---------- *)

type mv = VInt of int | VBool of bool | VOther of string | VOut  (* an integer outside the host's 63 bits: not (in_range) on any target *)

let unbar s = let n = String.length s in if n >= 2 && s.[0] = '|' && s.[n - 1] = '|' then String.sub s 1 (n - 2) else s

let mval v =
  match v with
  | "true" -> Some (VBool true)
  | "false" -> Some (VBool false)
  | _ -> (
      match int_of_string_opt v with
      | Some n -> Some (VInt n)
      | None -> if String.length v > 0 && v.[0] = '<' then Some (VOther v) else None)

let render = function VInt n -> string_of_int n | VBool b -> string_of_bool b | VOther s -> s | VOut -> "?"

(* ℤ arithmetic on OCaml ints: [None] when it would leave them (then nothing is decided) *)
let add a b = let s = a + b in if (a >= 0) = (b >= 0) && (s >= 0) <> (a >= 0) then None else Some s
let mul k a = if a = 0 || k = 0 then Some 0 else let p = k * a in if p / a <> k || (k = -1 && a = Stdlib.min_int) then None else Some p

(* a result outside the host's ints is outside nl's on every target (32 or 63 bits) *)
let out = function Some n -> VInt n | None -> VOut

let rec ev_term (m : Solver.model) decls (t : term) : mv option =
  let int t = match ev_term m decls t with Some (VInt n) -> Some n | _ -> None in
  let app sym args =
    match List.map (ev_term m decls) args with
    | vs when List.for_all (function Some VOut | None -> false | Some _ -> true) vs -> (
        let vs = List.map (fun v -> render (Option.get v)) vs in
        let sym = unbar sym in
        match List.find_map (function Solver.Fn { name; cases; default; _ } when unbar name = sym -> Some (cases, default) | _ -> None) m with
        | Some (cases, default) -> ( match List.assoc_opt vs cases with Some v -> mval v | None -> mval default)
        | None -> None)
    | _ -> None
  in
  match t with
  | Num n -> Some (VInt n)
  | Var x -> (
      let sym = unbar (smt_var x) in
      match List.find_map (function Solver.Const { name; value; _ } when unbar name = sym -> Some value | _ -> None) m with
      | Some v -> mval v
      | None -> None)
  | Measure (name, _, args) -> ( match List.map (term_sort decls) args with sorts -> app (smt_measure name sorts) args | exception Invalid_argument _ -> None)
  | Field (r, f, _) -> ( match term_sort decls r with s -> app (smt_field f s) [ r ] | exception Invalid_argument _ -> None)
  | Add (a, b) -> Option.bind (int a) (fun x -> Option.map (fun y -> out (add x y)) (int b))
  | Sub (a, b) -> Option.bind (int a) (fun x -> Option.map (fun y -> if y = Stdlib.min_int then VOut else out (add x (-y))) (int b))
  | Neg a -> Option.map (fun x -> if x = Stdlib.min_int then VOut else VInt (-x)) (int a)
  | Scale (k, a) -> Option.map (fun x -> out (mul k x)) (int a)
  | Div (a, k) -> if k = 0 then None else Option.map (fun x -> VInt (x / k)) (int a)
  | Mod (a, k) -> if k = 0 then None else Option.map (fun x -> VInt (x mod k)) (int a)
  | MulU (a, b) -> app "%mul" [ a; b ]
  | MulW (a, b) -> app "%mulw" [ a; b ]
  | DivU (a, b) -> app "%div" [ a; b ]
  | RemU (a, b) -> app "%rem" [ a; b ]
  | Ite (c, a, b) -> ( match ev_prop m decls c with Some true -> ev_term m decls a | Some false -> ev_term m decls b | None -> None)
  | Prop p -> Option.map (fun b -> VBool b) (ev_prop m decls p)

and ev_prop m decls (p : prop) : bool option =
  let e = ev_prop m decls in
  let ints a b = match (ev_term m decls a, ev_term m decls b) with Some (VInt x), Some (VInt y) -> Some (x, y) | _ -> None in
  match p with
  | True -> Some true
  | False -> Some false
  | Holds t -> ( match ev_term m decls t with Some (VBool b) -> Some b | _ -> None)
  | In_range t -> (
      match ev_term m decls t with
      | Some (VInt n) -> let lo, hi = Logic.int_range () in Some (lo <= n && n <= hi)
      | Some VOut -> Some false
      | _ -> None)
  | Not a -> Option.map not (e a)
  | And ps -> let vs = List.map e ps in if List.mem (Some false) vs then Some false else if List.for_all (( = ) (Some true)) vs then Some true else None
  | Or ps -> let vs = List.map e ps in if List.mem (Some true) vs then Some true else if List.for_all (( = ) (Some false)) vs then Some false else None
  | Imp (a, b) -> ( match (e a, e b) with Some false, _ | _, Some true -> Some true | Some true, Some false -> Some false | _ -> None)
  | Iff (a, b) -> ( match (e a, e b) with Some x, Some y -> Some (x = y) | _ -> None)
  | PIte (c, a, b) -> ( match e c with Some true -> e a | Some false -> e b | None -> None)
  | Eq (a, b) -> ( match (ev_term m decls a, ev_term m decls b) with Some VOut, _ | _, Some VOut -> None | Some x, Some y -> Some (x = y) | _ -> None)
  | Lt (a, b) -> Option.map (fun (x, y) -> x < y) (ints a b)
  | Le (a, b) -> Option.map (fun (x, y) -> x <= y) (ints a b)
  | Gt (a, b) -> Option.map (fun (x, y) -> x > y) (ints a b)
  | Ge (a, b) -> Option.map (fun (x, y) -> x >= y) (ints a b)

(* ---------- weakening ---------- *)

let solve solver ?(cache = true) ?(measax = fun _ _ _ _ -> []) ~rlimit (ks : Vc.kconstraint list) =
  let cur = Hashtbl.create 16 in
  let qs0 = List.map (fun (k : Vc.kconstraint) -> (k, candidates k)) ks in
  List.iter (fun ((k : Vc.kconstraint), qs) -> Hashtbl.replace cur k.kvar (k, qs)) qs0;
  let sizes = List.map (fun (_, qs) -> List.length qs) qs0 in
  let steps = ref 0 and passes = ref 0 and queries = ref 0 in
  let query ?(cfacts = []) decls hyps goal =
    incr queries;
    (* the parametric-measure instances first: Mulax scans them too *)
    let hyps = hyps @ measax cfacts decls hyps goal in
    (* the ground multiplication instances are theorems of ℤ about [mul], so a κ query may
       carry them as the final check does; without them a product joined through a let-bound [match]
       loses its literal bounds *)
    let hyps = hyps @ Mulax.instances hyps goal in
    match Logic.to_smt ~model:false decls hyps goal with
    | script -> Solver.check solver ~cache ~rlimit ~script ()
    | exception Invalid_argument m -> Solver.Unknown m
  in
  let proved ?cfacts decls hyps goal = query ?cfacts decls hyps goal = Solver.Unsat in
  let rec pass () =
    incr passes;
    let changed = ref false in
    List.iter
      (fun (k : Vc.kconstraint) ->
        List.iter
          (fun (c : Vc.kclause) ->
            let _, qs = Hashtbl.find cur k.kvar in
            let set keep =
              steps := !steps + List.length qs - List.length keep;
              changed := true;
              Hashtbl.replace cur k.kvar (k, keep)
            in
            if qs <> [] then
              match c.chead with
              | Some head when List.length head = 1 + List.length k.kformals ->
                  let hyps = List.filter (( <> ) True) (List.map (resolve_with (Hashtbl.find_opt cur)) c.chyps) in
                  let at q = inst_of k [ q ] head in
                  (* Houdini: when the conjunction is refuted, every candidate the model falsifies is not
                     implied and goes at once; one query per candidate only when the model decides
                     none (the fixpoint is the same greatest one either way) *)
                  let cfacts = c.cfacts in
                  let proved = proved ~cfacts and query = query ~cfacts in
                  let rec weaken qs =
                    match query k.kdecls hyps (inst_of k qs head) with
                    | Solver.Unsat -> qs
                    | Solver.Sat m -> (
                        let keep = List.filter (fun q -> ev_prop m k.kdecls (at q) <> Some false) qs in
                        match keep with
                        | [] -> []
                        | _ when List.length keep < List.length qs -> weaken keep
                        | _ -> List.filter (fun q -> proved k.kdecls hyps (at q)) qs)
                    | Solver.Timeout | Solver.Unknown _ -> List.filter (fun q -> proved k.kdecls hyps (at q)) qs
                  in
                  let keep = weaken qs in
                  if List.length keep < List.length qs then set keep
              | _ -> set [])
          k.kclauses)
      ks;
    if !changed then pass ()
  in
  if ks <> [] then pass ();
  let sol = List.map (fun (k : Vc.kconstraint) -> (k.kvar, Hashtbl.find cur k.kvar)) ks in
  ( sol,
    { kappas = List.length ks; candidates = List.fold_left ( + ) 0 sizes; qmax = List.fold_left max 0 sizes; steps = !steps;
      passes = !passes; queries = !queries } )

let apply sol (o : Vc.obligation) =
  let r p =
    match resolve sol p with
    | And ps -> ( match List.filter (( <> ) True) ps with [] -> True | [ q ] -> q | qs -> And qs)
    | p -> p
  in
  {
    o with
    hyps = List.filter (( <> ) True) (List.map r o.hyps);
    goal = r o.goal;
    env_excerpt = List.map (fun (b : Vc.binder) -> { b with refinement = r b.refinement }) o.env_excerpt;
    abinder = Option.map (fun (b : Vc.binder) -> { b with refinement = r b.refinement }) o.abinder;
    actual = (match o.abinder with Some b -> Some (Vc.actual_text { b with refinement = r b.refinement }) | None -> o.actual);
  }

let has_kappa p =
  let found = ref false in
  ignore (resolve_with (fun _ -> found := true; None) p);
  !found

let none : solution = []
let eval = ev_prop
