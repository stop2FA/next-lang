(* QF_UFLIA logic and its SMT-LIB2 encoding (spec 06 §2.1, §2.2, §9). *)

type sort = Int | Bool | U of string

type term =
  | Num of int
  | Var of string
  | Add of term * term
  | Sub of term * term
  | Neg of term
  | Scale of int * term
  | Div of term * int
  | Mod of term * int
  | MulU of term * term
  | MulW of term * term
  | DivU of term * term
  | RemU of term * term
  | Measure of string * sort * term list
  | Field of term * string * sort
  | Ite of prop * term * term
  | Prop of prop

and prop =
  | True
  | False
  | Holds of term
  | Not of prop
  | And of prop list
  | Or of prop list
  | Imp of prop * prop
  | Iff of prop * prop
  | PIte of prop * prop * prop
  | Eq of term * term
  | Lt of term * term
  | Le of term * term
  | Gt of term * term
  | Ge of term * term
  | In_range of term

(* the range of [int] on the target being checked: 63-bit native,
   32-bit under melange; read per call, so every script and evaluation sees the current file's target *)
let int_range () = Target.int_range !Target.current

(* ---------- sorts ---------- *)

let rec ty_name (t : Ty.t) =
  let app base = function [] -> base | args -> base ^ "<" ^ String.concat "," (List.map ty_name args) ^ ">" in
  match Ty.repr t with
  | TVar { contents = Unbound (id, _) } -> "'" ^ string_of_int id
  | TVar { contents = Link t } -> ty_name t
  (* A locally abstract or arm-local constant has its own sort named by its id; no user type is spelled `$abs..`. *)
  | TCon (p, []) when Ty.is_abstract p -> "$abs" ^ List.nth p.modpath 1
  | TCon (p, args) -> app (Ty.path_to_string p) args
  | TArrow (_, a, r) -> app "fn" [ a; r ]
  | TTuple ts -> app "tuple" ts
  | TRow r ->
      let r = Ty.view_row r in
      let tag (n, p) = match p with None -> n | Some p -> n ^ "(" ^ ty_name p ^ ")" in
      let rest = match r.rest with Closed -> [] | RVar _ -> [ ".." ] in
      "row<" ^ String.concat "," (List.map tag r.tags @ rest) ^ ">"

let sort_of_ty t = match ty_name t with "int" -> Int | "bool" -> Bool | s -> U s
let sort_name = function Int -> "int" | Bool -> "bool" | U s -> s

let in_range e = In_range e
let guarded_arith v e = PIte (In_range e, Eq (v, e), True)

(* ---------- surface printing ---------- *)

let app f args = "(" ^ String.concat " " (f :: args) ^ ")"

(* [ne]: [(not (= a b))] prints as [(<> a b)]; [star]: the integer product [mul] prints as the surface [( * a b)] *)
let rec term_str ?(star = false) ne t =
  let s = term_str ~star ne in
  match t with
  | Num n -> string_of_int n
  | Var x -> x
  | Add (a, b) -> app "+" [ s a; s b ]
  | Sub (a, b) -> app "-" [ s a; s b ]
  | Neg a -> app "neg" [ s a ]
  | Scale (k, a) -> app "*" [ string_of_int k; s a ]
  | Div (a, k) -> app "/" [ s a; string_of_int k ]
  | Mod (a, k) -> app "mod" [ s a; string_of_int k ]
  | MulU (a, b) -> app (if star then "*" else "mul") [ s a; s b ]
  | MulW (a, b) -> app "mulw" [ s a; s b ]
  | DivU (a, b) -> app "div" [ s a; s b ]
  | RemU (a, b) -> app "rem" [ s a; s b ]
  | Measure (m, _, args) -> app m (List.map s args)
  | Field (e, f, _) -> app "." [ s e; f ]
  | Ite (c, a, b) -> app "if" [ prop_str ~star ne c; s a; s b ]
  | Prop p -> prop_str ~star ne p

and prop_str ?(star = false) ne p =
  let t = term_str ~star ne and s = prop_str ~star ne in
  match p with
  | True -> "true"
  | False -> "false"
  | Holds e -> t e
  | Not (Eq (a, b)) when ne -> app "<>" [ t a; t b ]
  | Not a -> app "not" [ s a ]
  | And ps -> app "and" (List.map s ps)
  | Or ps -> app "or" (List.map s ps)
  | Imp (a, b) -> app "=>" [ s a; s b ]
  | Iff (a, b) -> app "<=>" [ s a; s b ]
  | PIte (c, a, b) -> app "if" [ s c; s a; s b ]
  | Eq (a, b) -> app "=" [ t a; t b ]
  | Lt (a, b) -> app "<" [ t a; t b ]
  | Le (a, b) -> app "<=" [ t a; t b ]
  | Gt (a, b) -> app ">" [ t a; t b ]
  | Ge (a, b) -> app ">=" [ t a; t b ]
  | In_range e -> app "in_range" [ t e ]

let term_to_string t = term_str false t
let term_to_surface t = term_str ~star:true true t
let to_string p = prop_str false p
let to_surface p = prop_str ~star:true true p
let to_obligation p = prop_str true p

(* ---------- SMT-LIB symbols ---------- *)

(* SMT-LIB reserved words, Core/Ints function names and Z3 built-ins an nl identifier could spell. *)
let reserved =
  [ "_"; "!"; "as"; "let"; "exists"; "forall"; "match"; "par"; "NUMERAL"; "DECIMAL"; "STRING"; "BINARY";
    "HEXADECIMAL"; "true"; "false"; "not"; "and"; "or"; "xor"; "=>"; "="; "distinct"; "ite"; "+"; "-";
    "*"; "/"; "div"; "mod"; "abs"; "rem"; "<"; "<="; ">"; ">="; "to_real"; "to_int"; "is_int"; "Int";
    "Bool"; "Real"; "Array"; "select"; "store"; "^"; "iff"; "implies"; "if"; "power"; "root-obj";
    "assert"; "check-sat"; "declare-const"; "declare-fun"; "define-fun"; "declare-sort"; "push"; "pop" ]

let is_simple_char c =
  (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || (c >= '0' && c <= '9')
  || String.contains "~!@$%^&*_-+=<>.?/" c

let is_simple s = s <> "" && String.for_all is_simple_char s && not (s.[0] >= '0' && s.[0] <= '9')

(* An nl-derived name as an SMT symbol (see the .mli). [%] never occurs in nl names. *)
let user_sym s =
  let s = if List.mem s reserved then s ^ "%" else s in
  let s = if s <> "" && (s.[0] = '@' || s.[0] = '.') then "%" ^ s else s in
  if is_simple s then s
  else
    let b = Buffer.create (String.length s + 2) in
    Buffer.add_char b '|';
    String.iter
      (function '|' -> Buffer.add_string b "%7C" | '\\' -> Buffer.add_string b "%5C" | c -> Buffer.add_char b c)
      s;
    Buffer.add_char b '|';
    Buffer.contents b

let smt_sort = function Int -> "Int" | Bool -> "Bool" | U s -> user_sym s
let measure_sym m args = user_sym (m ^ "%" ^ String.concat "," (List.map sort_name args))
let field_sym f r = user_sym ("%" ^ f ^ "%" ^ sort_name r)

(* ---------- SMT-LIB encoding ---------- *)

type decls = (string * sort) list

let num n = if n >= 0 then string_of_int n else "(- " ^ String.sub (string_of_int n) 1 (String.length (string_of_int n) - 1) ^ ")"

let rec sort_of decls = function
  | Num _ | Add _ | Sub _ | Neg _ | Scale _ | Div _ | Mod _ | MulU _ | MulW _ | DivU _ | RemU _ -> Int
  | Var x -> (
      match List.assoc_opt x decls with Some s -> s | None -> invalid_arg ("Logic.to_smt: undeclared binder " ^ x))
  | Measure (_, s, _) | Field (_, _, s) -> s
  | Ite (_, a, _) -> sort_of decls a
  | Prop _ -> Bool

(* Uninterpreted symbols in order of first occurrence. *)
type occ = { mutable sorts : sort list; mutable vars : (string * sort) list; mutable funs : (string * sort list * sort) list }

let collect decls props =
  let o = { sorts = []; vars = []; funs = [] } in
  let add_sort = function U _ as s when not (List.mem s o.sorts) -> o.sorts <- s :: o.sorts | _ -> () in
  let add_fun sym args res =
    if not (List.exists (fun (n, _, _) -> n = sym) o.funs) then (
      List.iter add_sort args;
      add_sort res;
      o.funs <- (sym, args, res) :: o.funs)
  in
  let rec term t =
    match t with
    | Num _ -> ()
    | Var x ->
        if not (List.mem_assoc x o.vars) then (
          let s = sort_of decls t in
          add_sort s;
          o.vars <- (x, s) :: o.vars)
    | Add (a, b) | Sub (a, b) | MulU (a, b) | MulW (a, b) | DivU (a, b) | RemU (a, b) -> term a; term b
    | Neg a | Scale (_, a) | Div (a, _) | Mod (a, _) -> term a
    | Measure (m, res, args) ->
        List.iter term args;
        let ss = List.map (sort_of decls) args in
        add_fun (measure_sym m ss) ss res
    | Field (e, f, res) ->
        term e;
        let r = sort_of decls e in
        add_fun (field_sym f r) [ r ] res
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
  (List.rev o.sorts, List.rev o.vars, List.rev o.funs)

let rec smt_term decls t =
  let s = smt_term decls in
  match t with
  | Num n -> num n
  | Var x -> user_sym x
  | Add (a, b) -> app "+" [ s a; s b ]
  | Sub (a, b) -> app "-" [ s a; s b ]
  | Neg a -> app "-" [ s a ]
  | Scale (k, a) -> app "*" [ num k; s a ]
  (* Truncating division by a literal k: for a >= 0 Euclidean div agrees with truncation (also for
     k < 0); for a < 0, a / k = -((-a) / k) and a mod k = -((-a) mod k). *)
  | Div (a, k) ->
      let a = s a in
      app "ite" [ app ">=" [ a; "0" ]; app "div" [ a; num k ]; app "-" [ app "div" [ app "-" [ a ]; num k ] ] ]
  | Mod (a, k) ->
      let a = s a in
      app "ite" [ app ">=" [ a; "0" ]; app "mod" [ a; num k ]; app "-" [ app "mod" [ app "-" [ a ]; num k ] ] ]
  | MulU (a, b) -> app "%mul" [ s a; s b ]
  | MulW (a, b) -> app "%mulw" [ s a; s b ]
  | DivU (a, b) -> app "%div" [ s a; s b ]
  | RemU (a, b) -> app "%rem" [ s a; s b ]
  | Measure (m, _, args) -> app (measure_sym m (List.map (sort_of decls) args)) (List.map s args)
  | Field (e, f, _) -> app (field_sym f (sort_of decls e)) [ s e ]
  | Ite (c, a, b) -> app "ite" [ smt_prop decls c; s a; s b ]
  | Prop p -> smt_prop decls p

and smt_prop decls p =
  let t = smt_term decls and s = smt_prop decls in
  match p with
  | True -> "true"
  | False -> "false"
  | Holds e -> t e
  | Not a -> app "not" [ s a ]
  | And [] -> "true"
  | And [ a ] | Or [ a ] -> s a
  | And ps -> app "and" (List.map s ps)
  | Or [] -> "false"
  | Or ps -> app "or" (List.map s ps)
  | Imp (a, b) -> app "=>" [ s a; s b ]
  | Iff (a, b) -> app "=" [ s a; s b ]
  | PIte (c, a, b) -> app "ite" [ s c; s a; s b ]
  | Eq (a, b) -> app "=" [ t a; t b ]
  | Lt (a, b) -> app "<" [ t a; t b ]
  | Le (a, b) -> app "<=" [ t a; t b ]
  | Gt (a, b) -> app ">" [ t a; t b ]
  | Ge (a, b) -> app ">=" [ t a; t b ]
  | In_range e -> app "%in_range" [ t e ]

let preamble ?(z = false) () =
  Printf.sprintf
    "(define-fun %%in_range ((x Int)) Bool %s)\n\
     (declare-fun %%mul (Int Int) Int)\n\
     (declare-fun %%mulw (Int Int) Int)\n\
     (declare-fun %%div (Int Int) Int)\n\
     (declare-fun %%rem (Int Int) Int)\n"
    (if z then "true" else let lo, hi = int_range () in Printf.sprintf "(and (<= %s x) (<= x %s))" (num lo) (num hi))

let to_smt ?(model = true) ?(z = false) decls hyps goal =
  let sorts, vars, funs = collect decls (hyps @ [ goal ]) in
  let b = Buffer.create 512 in
  let line s = Buffer.add_string b s; Buffer.add_char b '\n' in
  List.iter (fun s -> line (app "declare-sort" [ smt_sort s; "0" ])) sorts;
  Buffer.add_string b (preamble ~z ());
  List.iter (fun (x, s) -> line (app "declare-const" [ user_sym x; smt_sort s ])) vars;
  List.iter
    (fun (f, args, res) -> line (app "declare-fun" [ f; "(" ^ String.concat " " (List.map smt_sort args) ^ ")"; smt_sort res ]))
    funs;
  List.iter (fun h -> line (app "assert" [ smt_prop decls h ])) hyps;
  line (app "assert" [ app "not" [ smt_prop decls goal ] ]);
  line "(check-sat)";
  if model then line "(get-model)";
  Buffer.contents b

(* ---------- canonical form (06 §9) ---------- *)

type tok = Open | Close | Sym of string * string (* raw text, symbol identity ([|x|] is [x]) *) | Gap of string

let tokenize s =
  let n = String.length s in
  let rec go i acc =
    if i >= n then List.rev acc
    else
      match s.[i] with
      | '(' -> go (i + 1) (Open :: acc)
      | ')' -> go (i + 1) (Close :: acc)
      | ' ' | '\n' | '\t' | '\r' ->
          let j = ref i in
          while !j < n && String.contains " \n\t\r" s.[!j] do incr j done;
          go !j (Gap (String.sub s i (!j - i)) :: acc)
      | '|' ->
          let j = match String.index_from_opt s (i + 1) '|' with Some j -> j | None -> n - 1 in
          go (j + 1) (Sym (String.sub s i (j + 1 - i), String.sub s (i + 1) (max 0 (j - i - 1))) :: acc)
      | _ ->
          let j = ref i in
          while !j < n && not (String.contains "() \n\t\r|" s.[!j]) do incr j done;
          let a = String.sub s i (!j - i) in
          go !j (Sym (a, a) :: acc)
  in
  go 0 []

let canonicalise s =
  let toks = tokenize s in
  let rec declared acc = function
    | Open :: Sym (_, "declare-const") :: rest -> (
        match List.filter (function Gap _ -> false | _ -> true) rest with
        | Sym (_, x) :: _ -> declared (x :: acc) rest
        | _ -> declared acc rest)
    | _ :: rest -> declared acc rest
    | [] -> acc
  in
  let consts = declared [] toks in
  let names = ref [] in  (* (identity, (raw, canonical)), newest first *)
  let rename raw x =
    match List.assoc_opt x !names with
    | Some (_, y) -> y
    | None ->
        let y = "%" ^ string_of_int (List.length !names) in
        names := (x, (raw, y)) :: !names;
        y
  in
  let b = Buffer.create (String.length s) in
  List.iter
    (function
      | Open -> Buffer.add_char b '('
      | Close -> Buffer.add_char b ')'
      | Gap g -> Buffer.add_string b g
      | Sym (raw, x) -> Buffer.add_string b (if List.mem x consts then rename raw x else raw))
    toks;
  (Buffer.contents b, List.rev_map (fun (x, (raw, y)) -> (raw, x, y)) !names)

let canonical s = fst (canonicalise s)

let canonical_names s = snd (canonicalise s)

(* ---------- substitution ---------- *)

let rec map_term (f : term -> term option) (t : term) : term =
  match f t with
  | Some t' -> t'
  | None -> (
      let m = map_term f and p = map_prop f in
      match t with
      | Num _ | Var _ -> t
      | Add (a, b) -> Add (m a, m b)
      | Sub (a, b) -> Sub (m a, m b)
      | Neg a -> Neg (m a)
      | Scale (k, a) -> Scale (k, m a)
      | Div (a, k) -> Div (m a, k)
      | Mod (a, k) -> Mod (m a, k)
      | MulU (a, b) -> MulU (m a, m b)
      | MulW (a, b) -> MulW (m a, m b)
      | DivU (a, b) -> DivU (m a, m b)
      | RemU (a, b) -> RemU (m a, m b)
      | Measure (n, s, args) -> Measure (n, s, List.map m args)
      | Field (e, fl, s) -> Field (m e, fl, s)
      | Ite (c, a, b) -> Ite (p c, m a, m b)
      | Prop q -> Prop (p q))

and map_prop f (q : prop) : prop =
  let m = map_term f and p = map_prop f in
  match q with
  | True | False -> q
  | Holds t -> Holds (m t)
  | Not a -> Not (p a)
  | And ps -> And (List.map p ps)
  | Or ps -> Or (List.map p ps)
  | Imp (a, b) -> Imp (p a, p b)
  | Iff (a, b) -> Iff (p a, p b)
  | PIte (c, a, b) -> PIte (p c, p a, p b)
  | Eq (a, b) -> Eq (m a, m b)
  | Lt (a, b) -> Lt (m a, m b)
  | Le (a, b) -> Le (m a, m b)
  | Gt (a, b) -> Gt (m a, m b)
  | Ge (a, b) -> Ge (m a, m b)
  | In_range t -> In_range (m t)

let subst_var sub = function Var x -> List.assoc_opt x sub | _ -> None
let subst_term sub t = map_term (subst_var sub) t
let subst sub p = map_prop (subst_var sub) p

let rename_measures f p =
  let rec go = function
    | Measure (n, s, args) -> Some (Measure (f n, s, List.map (map_term go) args))
    | _ -> None
  in
  map_prop go p

let smt_var = user_sym
let smt_measure m args = measure_sym m args
let smt_field f r = field_sym f r
let term_sort = sort_of
