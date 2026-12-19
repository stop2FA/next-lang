(* The predicate grammar (spec 06 §2.3, §2.4). *)
open Logic

type field = { fsort : sort; mutable_ : bool }
type pred = { params : (string * sort) list; body : Sexp.t }

type scope = {
  binders : (string * sort) list;
  consts : (string * int) list;
  measures : (string * (sort list -> sort option)) list;
  preds : (string * pred) list;
  fields : sort -> string -> field option;
  canon : string -> string;
  arity : string -> int option;
  quant : (quant -> string) option;
  tysort : Sexp.t -> sort option;
}

and kind = Forall | Exists | Sum

and quant = { kind : kind; elem : sort; psorts : sort list; body : prop; key : string; written : Sexp.t }

let kind_name = function Forall -> "forall" | Exists -> "exists" | Sum -> "sum"

(* The identity of a generated measure: its kind, element sort,
   parameter sorts and positional body. *)
let quant_key kind elem psorts body =
  String.concat "|" [ kind_name kind; sort_name elem; String.concat "," (List.map sort_name psorts); to_string body ]

(* The positional names of a lowered body: the element, then the parameters; a sum's body is
   [(= %s e)]. *)
let pos_elem = "%0"
let pos_param i = "%" ^ string_of_int (i + 1)
let sum_res = "%s"

let arg_scope base args i ~refined =
  let earlier = List.filteri (fun j _ -> j < i) args in
  let named = List.filter_map (fun (n, s) -> Option.map (fun n -> (n, s)) n) earlier in
  { base with binders = (refined :: List.rev named) @ base.binders }

(* A parsed sub-expression: a term of a non-bool sort, or a formula (every bool value is one). *)
type v = T of term * sort | P of prop

exception Bad of Sexp.t * string * Diag.fix list

let bad ?(fixes = []) s msg = raise (Bad (s, msg, fixes))

(* Floats never appear in predicates (06 §2.1): no float-sorted value in any position. *)
let float_sort = U "float"
let show = Sexp.to_string
let outside s reason = bad s (Printf.sprintf "`%s` is not in the predicate grammar (06 §2.3): %s" (show s) reason)

(* [local]: a pred's parameters bound to its arguments; looked up before [scope.binders]. *)
(* [sorts]: the sorts of the entry scope's binders, which a pred expansion's scope no longer lists (a
   quantifier's parameters are binders of the entry scope); [inq]: inside a quantifier's body. *)
type env = {
  sc : scope;
  local : (string * v) list;
  all_preds : string list;  (* every pred name, for the hint *)
  sorts : (string * sort) list;
  inq : bool;
}

let of_term t = function Bool -> P (Holds t) | s -> T (t, s)
let sort_v = function T (_, s) -> s | P _ -> Bool
let term_v = function T (t, _) -> t | P (Holds t) -> t | P p -> Prop p

let lookup env x =
  match List.assoc_opt x env.local with
  | Some v -> `Val v
  | None -> (
      match List.assoc_opt x env.sc.binders with
      | Some s -> `Binder s
      | None -> ( match List.assoc_opt x env.sc.consts with Some n -> `Const n | None -> `Unbound))

(* A divisor or factor: an integer literal or a logic constant (06 §2.3 [k]). *)
let literal env (s : Sexp.t) =
  match s.node with
  | Atom (Int, n) -> Sexp.int_value n
  | Atom (Ident, x) -> ( match lookup env x with `Const n -> Some n | _ -> None)
  | _ -> None

(* The quantifier shape [(h ((x : T)) l body)]: the binder, the list, the body. *)
let quant_shape (args : Sexp.t list) =
  match args with
  | [ { node = List (Paren, [ { node = List (Paren, [ { node = Atom (Ident, x); _ }; { node = Atom (Ident, ":"); _ }; _ ]); _ } ]); _ }; l; b ] ->
      Some (x, l, b)
  | _ -> None

(* The element sort of a list sort ([list<line>] -> [line]). *)
let elem_of = function
  | U n when String.length n > 6 && String.sub n 0 5 = "list<" && n.[String.length n - 1] = '>' -> (
      match String.sub n 5 (String.length n - 6) with "int" -> Some Int | "bool" -> Some Bool | e -> Some (U e))
  | _ -> None

(* A parameter atom: a binder, or an immutable field chain on one. *)
let rec atom_root = function Var x -> Some x | Field (t, _, _) -> atom_root t | _ -> None

let atom_sort env t =
  match t with
  | Var x -> List.assoc_opt x env.sorts
  | Field (_, _, srt) -> Some srt
  | _ -> None

(* Does [t] occur in the term / formula? *)
let rec t_mentions t u =
  u = t
  ||
  match u with
  | Num _ | Var _ -> false
  | Add (a, b) | Sub (a, b) | MulU (a, b) | MulW (a, b) | DivU (a, b) | RemU (a, b) -> t_mentions t a || t_mentions t b
  | Neg a | Scale (_, a) | Div (a, _) | Mod (a, _) | Field (a, _, _) -> t_mentions t a
  | Measure (_, _, args) -> List.exists (t_mentions t) args
  | Ite (c, a, b) -> p_mentions t c || t_mentions t a || t_mentions t b
  | Prop p -> p_mentions t p

and p_mentions t p =
  match p with
  | True | False -> false
  | Holds u | In_range u -> t_mentions t u
  | Not a -> p_mentions t a
  | And ps | Or ps -> List.exists (p_mentions t) ps
  | Imp (a, b) | Iff (a, b) -> p_mentions t a || p_mentions t b
  | PIte (c, a, b) -> p_mentions t c || p_mentions t a || p_mentions t b
  | Eq (a, b) | Lt (a, b) | Le (a, b) | Gt (a, b) | Ge (a, b) -> t_mentions t a || t_mentions t b

(* The parameter atoms of a quantifier body over the element [qx], deduplicated, in first-occurrence
   order (left to right, outer before inner). *)
let rec t_atoms qx acc u =
  match atom_root u with
  | Some r when r <> qx && r <> sum_res -> if List.mem u acc then acc else acc @ [ u ]
  | Some _ -> acc
  | None -> (
      match u with
      | Num _ | Var _ -> acc
      | Field (a, _, _) -> t_atoms qx acc a
      | Add (a, b) | Sub (a, b) | MulU (a, b) | MulW (a, b) | DivU (a, b) | RemU (a, b) -> t_atoms qx (t_atoms qx acc a) b
      | Neg a | Scale (_, a) | Div (a, _) | Mod (a, _) -> t_atoms qx acc a
      | Measure (_, _, args) -> List.fold_left (t_atoms qx) acc args
      | Ite (c, a, b) -> t_atoms qx (t_atoms qx (p_atoms qx acc c) a) b
      | Prop p -> p_atoms qx acc p)

and p_atoms qx acc p =
  match p with
  | True | False -> acc
  | Holds u | In_range u -> t_atoms qx acc u
  | Not a -> p_atoms qx acc a
  | And ps | Or ps -> List.fold_left (p_atoms qx) acc ps
  | Imp (a, b) | Iff (a, b) -> p_atoms qx (p_atoms qx acc a) b
  | PIte (c, a, b) -> p_atoms qx (p_atoms qx (p_atoms qx acc c) a) b
  | Eq (a, b) | Lt (a, b) | Le (a, b) | Gt (a, b) | Ge (a, b) -> t_atoms qx (t_atoms qx acc a) b

(* The body with the element as [%0] and the parameter atoms as [%1 .. %n]. *)
let positional qx params body =
  let f u =
    if u = Var qx then Some (Var pos_elem)
    else
      let rec idx i = function [] -> None | a :: r -> if a = u then Some (Var (pos_param i)) else idx (i + 1) r in
      idx 0 params
  in
  map_prop f body

(* The written type [T] of a quantifier [(h ((x : T)) l b)]. *)
let binder_ty (s : Sexp.t) =
  match s.node with
  | List (Paren, [ _; { node = List (Paren, [ { node = List (Paren, [ _; _; t ]); _ } ]); _ }; _; _ ]) -> t
  | _ -> s

(* A sort as the type it is written as: [list<int>] -> [(list int)]. *)
let sort_text srt =
  let n = sort_name srt in
  let len = String.length n in
  let rec node i =
    let j = ref i in
    while !j < len && not (String.contains "<,>" n.[!j]) do incr j done;
    let name = String.sub n i (!j - i) in
    if !j < len && n.[!j] = '<' then
      let rec args k acc =
        let a, k = node k in
        if k < len && n.[k] = ',' then args (k + 1) (a :: acc) else (List.rev (a :: acc), if k < len && n.[k] = '>' then k + 1 else k)
      in
      let a, k = args (!j + 1) [] in
      ("(" ^ String.concat " " (name :: a) ^ ")", k)
    else (name, !j)
  in
  fst (node 0)

let is_quantifier = function "forall" | "exists" | "lambda" -> true | _ -> false

let transparent_measure = function
  | "List.length" -> Some "len"
  | "Array.length" -> Some "alen"
  | "Iarray.length" -> Some "alen"
  | "String.length" -> Some "slen"
  | _ -> None

let rec any env (s : Sexp.t) : v =
  match s.node with
  | Atom ((Bool | Ident), "true") -> P True
  | Atom ((Bool | Ident), "false") -> P False
  | Atom (Int, n) -> ( match Sexp.int_value n with Some n -> T (Num n, Int) | None -> outside s "not an int literal")
  | Atom (Ident, x) -> (
      match lookup env x with
      | `Val v -> v
      | `Binder (U "float") -> bad s (Printf.sprintf "float binder `%s`" x)
      | `Binder srt -> of_term (Var x) srt
      | `Const n -> T (Num n, Int)
      | `Unbound when String.length x > 1 && (x.[0] = '~' || x.[0] = '?') -> bad s (Printf.sprintf "a labelled argument `%s` in a predicate: arguments there are positional" x)
      | `Unbound -> bad s (Printf.sprintf "unbound binder `%s`" x))
  | List (Paren, ({ node = Atom (Ident, h); _ } :: args)) -> app env s h args
  | List (Paren, ({ node = List (Paren, { node = Atom (Ident, h); _ } :: _); _ } :: _)) when is_quantifier h ->
      bad s "quantifier or lambda"
  | _ -> outside s "not a predicate term"

and prop env s = match any env s with P p -> p | T _ -> outside s "a bool predicate expected"

and int env whole s = match any env s with T (t, Int) -> t | _ -> outside whole "int operands expected"

and app env s h args =
  let arity n = if List.length args <> n then outside s (Printf.sprintf "expected %d argument%s" n (if n = 1 then "" else "s")) in
  let two () = arity 2; (List.nth args 0, List.nth args 1) in
  let ints2 () = let a, b = two () in (int env s a, int env s b) in
  match h with
  | "not" -> arity 1; P (Not (prop env (List.hd args)))
  | "and" | "or" ->
      if List.length args < 2 then outside s "expected 2 or more arguments";
      let ps = List.map (prop env) args in
      P (if h = "and" then And ps else Or ps)
  | "=>" -> let a, b = two () in P (Imp (prop env a, prop env b))
  | "<=>" -> let a, b = two () in P (Iff (prop env a, prop env b))
  | "if" -> (
      arity 3;
      let c = prop env (List.nth args 0) in
      match (any env (List.nth args 1), any env (List.nth args 2)) with
      | P a, P b -> P (PIte (c, a, b))
      | T (a, sa), T (b, sb) when sa = sb -> T (Ite (c, a, b), sa)
      | _ -> outside s "the branches have different sorts")
  | "=" | "<>" -> (
      let a, b = two () in
      let p =
        match (any env a, any env b) with
        | P a, P b -> Iff (a, b)
        | T (a, sa), T (b, sb) when sa = sb -> Eq (a, b)
        | _ -> bad s (Printf.sprintf "`%s` compares different sorts" (show s))
      in
      P (if h = "=" then p else Not p))
  | "<" -> let a, b = ints2 () in P (Lt (a, b))
  | "<=" -> let a, b = ints2 () in P (Le (a, b))
  | ">" -> let a, b = ints2 () in P (Gt (a, b))
  | ">=" -> let a, b = ints2 () in P (Ge (a, b))
  | "+" -> let a, b = ints2 () in T (Add (a, b), Int)
  | "-" -> let a, b = ints2 () in T (Sub (a, b), Int)
  | "neg" -> arity 1; T (Neg (int env s (List.hd args)), Int)
  | "*" -> (
      let a, b = two () in
      match (literal env a, literal env b) with
      | Some k, _ -> T (Scale (k, int env s b), Int)
      | None, Some k -> T (Scale (k, int env s a), Int)
      (* the ℤ product [mul], with the ground instances of Mulax as its theory *)
      | None, None -> let a = int env s a in T (MulU (a, int env s b), Int))
  | "/" | "mod" -> (
      let a, k = two () in
      match literal env k with
      | Some 0 -> outside s "the divisor must be a nonzero literal or logic constant"
      | Some k -> let a = int env s a in T ((if h = "/" then Div (a, k) else Mod (a, k)), Int)
      | None -> bad s (Printf.sprintf "non-literal divisor `%s` in `%s`" (show k) (show s)))
  | "." -> (
      let e, f = two () in
      let f = match Sexp.ident_name f with Some f -> f | None -> outside s "a field name expected" in
      (* a qualified label names its module; the receiver's record sort selects the field *)
      let f = snd (Env.split_label f) in
      match any env e with
      | T (t, (U r as rs)) -> (
          match env.sc.fields rs f with
          | None -> outside s (Printf.sprintf "no field `%s` on %s" f r)
          | Some { mutable_ = true; _ } -> bad s (Printf.sprintf "mutable field `%s`" (show s))
          | Some { fsort; _ } when fsort = float_sort -> bad s (Printf.sprintf "float field `%s`" (show s))
          | Some { fsort; _ } -> of_term (Field (t, f, fsort)) fsort)
      | _ -> outside s "a record expected")
  | "Int.abs" ->
      arity 1;
      let x = int env s (List.hd args) in
      T (Ite (Lt (x, Num 0), Neg x, x), Int)
  | "Int.max" | "Int.min" ->
      let x, y = ints2 () in
      T (Ite ((if h = "Int.max" then Ge (x, y) else Le (x, y)), x, y), Int)
  | ("forall" | "exists" | "sum") when quant_shape args <> None -> quant env s h (Option.get (quant_shape args))
  | _ when is_quantifier h -> bad s "quantifier or lambda"
  | _ -> (
      (* a transparent prelude function is the prelude measure whatever a module declares: looked up
         by its own spelling first (a scope that shadows [len] lists [List.length] too), and named by
         the prelude symbol, not through [canon] *)
      let key, name =
        match transparent_measure h with
        | Some m -> ((if List.mem_assoc h env.sc.measures then h else m), m)
        | None -> (h, env.sc.canon h)
      in
      let m = name in
      match List.assoc_opt key env.sc.measures with
      | Some sig_ -> (
          let vs = List.map (any env) args in
          let ss = List.map sort_v vs in
          match sig_ ss with
          | Some r when r = float_sort || List.mem float_sort ss -> bad s (Printf.sprintf "float measure `%s`" m)
          | Some r -> of_term (Measure (m, r, List.map term_v vs)) r
          | None -> (
              match env.sc.arity key with
              | Some n when List.length args <> n + 1 ->
                  bad s (Printf.sprintf "measure `%s` takes %d extra argument%s" h n (if n = 1 then "" else "s"))
              | _ -> outside s "ill-sorted measure application"))
      | None -> (
          match List.assoc_opt h env.sc.preds with
          | Some q -> expand env s h q args
          | None ->
              let fixes =
                if List.mem h env.all_preds then
                  [ { Diag.title = "preds are non-recursive and must be declared before use"; applicability = Hint;
                      kind = None; cls = Local; edits = [] } ]
                else []
              in
              bad ~fixes s (Printf.sprintf "program function `%s` called in a predicate" h)))

(* Inline [h] (06 §2.4): its body, in a scope of its parameters and the preds declared before it. *)
and expand env s h q args =
  arity_of s q args;
  List.iter (fun (x, srt) -> if srt = float_sort then bad s (Printf.sprintf "float parameter `%s`" x)) q.params;
  let vs = List.map (any env) args in
  List.iter2
    (fun (x, srt) v -> if sort_v v <> srt then outside s (Printf.sprintf "argument `%s` of %s has the wrong sort" x h))
    q.params vs;
  let rec before = function [] -> [] | (n, _) :: _ when n = h -> [] | p :: rest -> p :: before rest in
  let sc = { env.sc with binders = []; preds = before env.sc.preds } in
  P (prop { env with sc; local = List.combine (List.map fst q.params) vs } q.body)

(* [(forall ((x : T)) l p)], [(exists ..)], [(sum ((x : T)) l e)]: the
   application [(%g l k1 .. kn)] of the generated measure the scope's [quant] names. The parameters
   [k1 .. kn] are the maximal atoms of the body other than the element (a binder or an immutable field
   chain on one: [(. o cap)]), in first-occurrence order; the element's sort is the list's. *)
and quant env s h (x, l, b) =
  if env.inq then bad s "nested quantifiers are not supported in v0; declare a measure for the inner one";
  let lower = match env.sc.quant with Some f -> f | None -> bad s "quantifier or lambda" in
  let kind = match h with "forall" -> Forall | "exists" -> Exists | _ -> Sum in
  let lt, elem =
    match any env l with
    | T (t, ls) -> ( match elem_of ls with Some e -> (t, e) | None -> outside l "a list expected")
    | P _ -> outside l "a list expected"
  in
  if elem = float_sort then bad s (Printf.sprintf "float binder `%s`" x);
  (match (s.node, env.sc.tysort (binder_ty s)) with
   | List (Paren, _ :: ({ node = List (Paren, [ bnd ]); _ }) :: _), Some srt when srt <> elem && not (String.contains (sort_name elem) '$' || String.contains (sort_name elem) '\'') ->
       let unpct t = String.concat "" (String.split_on_char '%' t) in
       bad bnd
         (Printf.sprintf "the binder of `%s` is `%s` but `%s` is a `%s`" h (unpct (show bnd)) (unpct (show l))
            (sort_text (U ("list<" ^ sort_name elem ^ ">"))))
   | _ -> ());
  let qx = "%q" in
  let env' = { env with local = (x, of_term (Var qx) elem) :: env.local; inq = true } in
  let body =
    match kind with
    | Sum -> ( match any env' b with T (t, Int) -> Eq (Var sum_res, t) | _ -> outside b "an int body expected")
    | Forall | Exists -> prop env' b
  in
  if p_mentions lt body then
    bad b
      (Printf.sprintf "the body of `%s` may not mention the list `%s` itself; bind what you need to a parameter" h
         (String.concat "" (String.split_on_char '%' (show l))));
  let params = p_atoms qx [] body in
  let psorts =
    List.map
      (fun t -> match atom_sort env t with Some srt -> srt | None -> outside s "a parameter of unknown sort")
      params
  in
  let body = positional qx params body in
  let key = quant_key kind elem psorts body in
  let res = if kind = Sum then Int else Bool in
  let g = lower { kind; elem; psorts; body; key; written = s } in
  of_term (Measure (g, res, lt :: params)) res

and arity_of s q args =
  let n = List.length q.params in
  if List.length args <> n then outside s (Printf.sprintf "expected %d argument%s" n (if n = 1 then "" else "s"))

let parse scope s =
  match prop { sc = scope; local = []; all_preds = List.map fst scope.preds; sorts = scope.binders; inq = false } s with
  | p -> Ok p
  | exception Bad (at, msg, fixes) -> Error (Diag.make ~code:"refine/bad-pred" ~span:at.span ~path:at.path ~fixes msg)
