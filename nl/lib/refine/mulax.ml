(* Ground multiplication axiom instances (spec 06 §2.1, §2.2). See the .mli.

   Every instance is a theorem of ℤ about [mul] (the ℤ product, [%mul] in the solver) with the actual
   argument terms substituted: no quantifier, so the obligation stays QF_UFLIA. None mentions [mulw]
   (the wrapped product): that one is tied to [mul] only by the bridge [(=> (in_range (mul a b)) (=
   (mulw a b) (mul a b)))] that Vc emits with the program product. *)
open Logic

let cap = 64

(* every [MulU] term of the props, in order of first occurrence (outer before inner, left to right) *)
let products props =
  let acc = ref [] in
  let add t = if not (List.mem t !acc) then acc := t :: !acc in
  let rec term t =
    match t with
    | Num _ | Var _ -> ()
    | MulU (a, b) -> add t; term a; term b
    | Add (a, b) | Sub (a, b) | MulW (a, b) | DivU (a, b) | RemU (a, b) -> term a; term b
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
  List.iter prop props;
  List.rev !acc

(* the facts asserted outright: each hypothesis, its top-level conjunctions flattened *)
let rec conjuncts = function And ps -> List.concat_map conjuncts ps | p -> [ p ]

(* The literal bounds of [t] syntactically present among the facts, [A >= 0] only, in either
   orientation: the tightest upper bound [(<= t A)] or [(>= A t)] and the tightest lower bound
   [(>= t A')] or [(<= A' t)] (as in [{x : int | (<= 0 x)}]). A strict bound counts as the
   integer bound it implies: [(< t K)] or [(> K t)] as [(<= t K-1)], [(> t K)] or [(< K t)] as
   [(>= t K+1)] (as in [{q : int | (> q 0)}]). Every such fact is asserted, so the tightest
   one implies the others; one instance per side keeps the count down. *)
let tightest pick bound_of facts =
  List.fold_left (fun acc p -> match bound_of p with Some k when k >= 0 -> Some (match acc with Some j -> pick j k | None -> k) | _ -> acc) None facts

let upper facts t =
  tightest min
    (function
      | (Le (a, Num k) | Ge (Num k, a)) when a = t -> Some k
      | (Lt (a, Num k) | Gt (Num k, a)) when a = t && k > Stdlib.min_int -> Some (k - 1)
      | _ -> None)
    facts

let lower facts t =
  tightest max
    (function
      | (Ge (a, Num k) | Le (Num k, a)) when a = t -> Some k
      | (Gt (a, Num k) | Lt (Num k, a)) when a = t && k < Stdlib.max_int -> Some (k + 1)
      | _ -> None)
    facts

(* [x * y] for [x, y >= 0], [None] when it leaves the 63 bits (the instance is then skipped) *)
let checked_mul x y = if x = 0 || y = 0 then Some 0 else if x > Stdlib.max_int / y then None else Some (x * y)

let ge0 t = Ge (t, Num 0)

(* (1)-(5) for the product [m = (mul a b)] *)
let own facts m a b =
  let comm = if a = b then [] else [ Eq (m, MulU (b, a)) ] in
  let units =
    [ Imp (Eq (a, Num 0), Eq (m, Num 0)); Imp (Eq (b, Num 0), Eq (m, Num 0)); Imp (Eq (a, Num 1), Eq (m, b));
      Imp (Eq (b, Num 1), Eq (m, a)) ]
  in
  let sign =
    [ Imp (And [ ge0 a; ge0 b ], ge0 m); Imp (And [ ge0 a; Le (b, Num 0) ], Le (m, Num 0));
      Imp (And [ Le (a, Num 0); ge0 b ], Le (m, Num 0)); Imp (And [ Le (a, Num 0); Le (b, Num 0) ], ge0 m);
      Imp (And [ Gt (a, Num 0); Gt (b, Num 0) ], Gt (m, Num 0)) ]
  in
  let growth = [ Imp (And [ ge0 a; Ge (b, Num 1) ], Ge (m, a)); Imp (And [ ge0 b; Ge (a, Num 1) ], Ge (m, b)) ] in
  (* a lower bound A'·B' = 0 says no more than the sign instance and would only spend a cap slot *)
  let bound ?(skip_zero = false) side mk =
    match (side facts a, side facts b) with
    | Some ka, Some kb -> (
        match checked_mul ka kb with
        | Some 0 when skip_zero -> []
        | Some k -> [ Imp (And [ ge0 a; ge0 b; mk a (Num ka); mk b (Num kb) ], mk m (Num k)) ]
        | None -> [])
    | _ -> []
  in
  comm @ units @ sign @ growth @ bound upper (fun x y -> Le (x, y)) @ bound ~skip_zero:true lower (fun x y -> Ge (x, y))

(* (6) for an earlier product [p] and the product [m], when they share an operand position: both
   directions of [(=> (and (>= a 0) (<= b c)) (<= (mul a b) (mul a c)))], and the mirror for a shared
   second operand *)
let mono p m =
  match (p, m) with
  | MulU (a, b), MulU (a', c) when a = a' && b <> c ->
      [ Imp (And [ ge0 a; Le (b, c) ], Le (p, m)); Imp (And [ ge0 a; Le (c, b) ], Le (m, p)) ]
  | MulU (b, a), MulU (c, a') when a = a' && b <> c ->
      [ Imp (And [ ge0 a; Le (b, c) ], Le (p, m)); Imp (And [ ge0 a; Le (c, b) ], Le (m, p)) ]
  | _ -> []

(* distinct, in generation order, cut at [cap]: generation stops once the cap is reached, so the
   monotonicity pairs of a product-heavy obligation are not all built first *)
let instances hyps goal =
  let facts = List.concat_map conjuncts hyps in
  let seen = Hashtbl.create cap and out = ref [] and n = ref 0 in
  let add p = if !n < cap && not (Hashtbl.mem seen p) then (Hashtbl.add seen p (); out := p :: !out; incr n) in
  let step earlier m =
    match m with
    | MulU (a, b) when !n < cap ->
        List.iter add (own facts m a b);
        List.iter (fun p -> if !n < cap then List.iter add (mono p m)) earlier;
        earlier @ [ m ]
    | _ -> earlier
  in
  ignore (List.fold_left step [] (products (hyps @ [ goal ])));
  List.rev !out
