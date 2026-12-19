(* Ground instances of parametric measures (spec 06 §3.1a). See the .mli.

   Every instance is an equation of a measure's definition at a value whose head constructor is
   known (its constructor fact), or a fact derived from the definition (non-negativity, the
   transparent record equation), with the actual terms substituted: no quantifier, so the
   obligation stays QF_UFLIA. *)
open Logic

let cap = 64

module TM = Map.Make (struct
  type t = term

  let compare = compare
end)

let path_of name = String.split_on_char '.' name

(* Every application [(m v k1 .. kn)] of a parametric measure ([n >= 1]) in the props, in order of
   first occurrence (outer before inner, left to right). *)
let applications env props =
  let acc = ref [] in
  let add t = if not (List.mem t !acc) then acc := t :: !acc in
  let rec term t =
    match t with
    | Num _ | Var _ -> ()
    | Measure (m, _, (_ :: ks as args)) ->
        let n = Lift.param_arity env (path_of m) in
        if n >= 1 && List.length ks = n then add t;
        List.iter term args
    | Measure (_, _, []) -> ()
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
  List.iter prop props;
  List.rev !acc

let uninterpreted decls t = match term_sort decls t with U _ -> true | Int | Bool -> false | exception Invalid_argument _ -> false

(* The union-find of the hypotheses' top-level equalities on uninterpreted sorts: a map from
   each term met to its parent; the root of a class is its first-occurring term (the terms are met
   in hypothesis order, left side first), so the classes do not depend on anything but that order. *)
let classes decls hyps =
  let order = ref TM.empty and n = ref 0 in
  let index t =
    match TM.find_opt t !order with
    | Some i -> i
    | None ->
        let i = !n in
        incr n;
        order := TM.add t i !order;
        i
  in
  let rec find parent t = match TM.find_opt t parent with Some p when p <> t -> find parent p | _ -> t in
  let union parent a b =
    ignore (index a);
    ignore (index b);
    let ra = find parent a and rb = find parent b in
    if ra = rb then parent
    else
      let ra, rb = if TM.find ra !order <= TM.find rb !order then (ra, rb) else (rb, ra) in
      TM.add rb ra (if TM.mem ra parent then parent else TM.add ra ra parent)
  in
  let parent =
    List.fold_left
      (fun parent h -> match h with Eq (a, b) when a <> b && uninterpreted decls a -> union parent a b | _ -> parent)
      TM.empty
      (List.concat_map Mulax.conjuncts hyps)
  in
  find parent

let rec instances env ~mp ?(abstract = []) ~decls (cfacts : Vc.ctor_fact list) hyps goal =
  match applications env (hyps @ [ goal ]) with
  | [] -> []  (* no parametric application (every n = 0 obligation): no work at all *)
  | apps -> generate env ~mp ~abstract ~decls cfacts hyps apps

and generate env ~mp ~abstract ~decls (cfacts : Vc.ctor_fact list) hyps apps0 =
  let hidden m = List.mem m abstract && not (Vc.is_prefix (Vc.measure_module m) mp) in
  let revealed p = not (List.exists hidden (Vc.measures_of p)) in
  let root = classes decls hyps in
  (* the constructor facts of a term's class, in generation order *)
  let facts_of t =
    let r = root t in
    List.filter (fun (f : Vc.ctor_fact) -> root f.cf_v = r) cfacts
  in
  let seen = Hashtbl.create cap and out = ref [] and n = ref 0 in
  let add p = if !n < cap && revealed p && not (Hashtbl.mem seen p) then (Hashtbl.add seen p (); out := p :: !out; incr n) in
  (* the facts of one application [(m v k..)]: the arm equation for each constructor fact of [v]'s
     class (stated on [v], never on the representative), its non-negativity, its transparent
     record equation *)
  let one app =
    match app with
    | Measure (m, r, v :: ks) ->
        List.iter
          (fun (f : Vc.ctor_fact) ->
            if !n < cap then
              Option.iter add (Lift.arm_eq env ~measure:(path_of m) ~ctor:f.cf_ctor ~sort:f.cf_sort ~v ~args:f.cf_args ~extra:ks))
          (facts_of v);
        if r = Int && Lift.param_nonneg env m then add (Ge (app, Num 0));
        if Vc.is_prefix (Vc.measure_module m) mp then
          (match term_sort decls v with
           | s -> Option.iter add (Lift.transparent_app env ~measure:m ~sort:s ~v ~extra:ks)
           | exception Invalid_argument _ -> ())
    | _ -> ()
  in
  (* round k + 1 takes the applications that round k's instances introduce *)
  let done_ = Hashtbl.create cap in
  let rec rounds apps =
    let fresh = List.filter (fun a -> not (Hashtbl.mem done_ a)) apps in
    if fresh <> [] && !n < cap then (
      let before = !out in
      List.iter (fun a -> Hashtbl.replace done_ a (); if !n < cap then one a) fresh;
      let rec added l = if l == before then [] else match l with p :: r -> p :: added r | [] -> [] in
      rounds (applications env (List.rev (added !out))))
  in
  rounds apps0;
  List.rev !out
