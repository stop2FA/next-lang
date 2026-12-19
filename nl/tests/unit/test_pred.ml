(* The predicate grammar (M5; spec 06 §2.3, §2.4). *)
open Nl

(* Read [s] as the argument of a wrapper form, so a bare atom is a form too. *)
let sx s =
  match (List.hd (Reader.read_string ~file:"t" ("(_ " ^ s ^ ")")).tops).form.node with
  | List (_, [ _; e ]) -> e
  | _ -> failwith "sx"

let prefix p s = String.length s >= String.length p && String.sub s 0 (String.length p) = p

let measures : (string * (Logic.sort list -> Logic.sort option)) list =
  let on p r = function [ Logic.U s ] when prefix p s -> Some r | _ -> None in
  [ ("len", on "list<" Logic.Int); ("alen", on "array<" Logic.Int); ("slen", on "string" Logic.Int);
    ("is-Some", on "option<" Logic.Bool); ("hd-pos", on "list<" Logic.Bool); ("fsum", on "list<" (Logic.U "float")) ]

let fields (s : Logic.sort) f : Pred.field option =
  match (s, f) with
  | U "pt", "x" -> Some { fsort = Int; mutable_ = false }
  | U "pt", "ok" -> Some { fsort = Bool; mutable_ = false }
  | U "pt", "w" -> Some { fsort = U "float"; mutable_ = false }
  | U "cell", "f" -> Some { fsort = Int; mutable_ = true }
  | _ -> None

let pred params body : Pred.pred = { params; body = sx body }

let scope : Pred.scope =
  {
    binders =
      [ ("v", Int); ("x", Int); ("y", Int); ("n", Int); ("b", Bool); ("c", Bool); ("xs", U "list<int>");
        ("a", U "array<int>"); ("s", U "string"); ("o", U "option<int>"); ("p", U "pt"); ("r", U "cell");
        ("fl", U "float") ];
    consts = [ ("cap", 10); ("zero", 0) ];
    measures;
    preds =
      [ ("pos", pred [ ("x", Int) ] "(< 0 x)");
        ("between", pred [ ("lo", Int); ("hi", Int); ("x", Int) ] "(and (<= lo x) (< x hi))");
        ("both", pred [ ("p", Bool); ("q", Bool) ] "(and p q)");
        ("pos2", pred [ ("a", Int); ("b", Int) ] "(and (pos a) (pos b))");
        ("leaky", pred [ ("a", Int) ] "(< a y)");
        ("self", pred [ ("a", Int) ] "(self a)");
        ("fpos", pred [ ("x", U "float") ] "true") ];
    fields;
    canon = Fun.id;
    arity = (fun _ -> None);
    quant = None;
    tysort = (fun _ -> None);
  }

let parse ?(scope = scope) s = Pred.parse scope (sx s)

let ok ?scope src expected =
  Run.register ("pred: accepts " ^ src) (fun () ->
    match parse ?scope src with
    | Ok p -> Run.eq (Logic.to_string p) expected
    | Error d -> failwith (d.code ^ ": " ^ d.message))

let bad ?scope src msg =
  Run.register ("pred: rejects " ^ src) (fun () ->
    match parse ?scope src with
    | Ok p -> failwith ("accepted as " ^ Logic.to_string p)
    | Error d ->
        Run.eq d.code "refine/bad-pred";
        Run.eq d.severity Diag.Error;
        Run.eq d.message msg)

let init () =
  (* p productions *)
  ok "true" "true";
  ok "false" "false";
  ok "b" "b";
  ok "(not b)" "(not b)";
  ok "(and b c)" "(and b c)";
  ok "(and b c (< x y))" "(and b c (< x y))";
  ok "(or b c)" "(or b c)";
  ok "(or b c b c)" "(or b c b c)";
  ok "(=> b c)" "(=> b c)";
  ok "(<=> b c)" "(<=> b c)";
  ok "(if b c (< x 0))" "(if b c (< x 0))";
  ok "(= x y)" "(= x y)";
  ok "(= xs xs)" "(= xs xs)";
  ok "(= p p)" "(= p p)";
  ok "(= b c)" "(<=> b c)";
  ok "(= (is-Some o) true)" "(<=> (is-Some o) true)";
  ok "(<> x y)" "(not (= x y))";
  ok "(<> b c)" "(not (<=> b c))";
  ok "(< x y)" "(< x y)";
  ok "(<= x y)" "(<= x y)";
  ok "(> x y)" "(> x y)";
  ok "(>= x y)" "(>= x y)";
  ok "(is-Some o)" "(is-Some o)";
  ok "(. p ok)" "(. p ok)";
  (* e productions *)
  ok "(= v 3)" "(= v 3)";
  ok "(= v -3)" "(= v -3)";
  ok "(< v cap)" "(< v 10)";
  ok "(= v (+ x y))" "(= v (+ x y))";
  ok "(= v (- x y))" "(= v (- x y))";
  ok "(= v (neg x))" "(= v (neg x))";
  ok "(= v (* 2 x))" "(= v (* 2 x))";
  ok "(= v (* x 2))" "(= v (* 2 x))";
  ok "(= v (* cap x))" "(= v (* 10 x))";
  ok "(= v (/ x 2))" "(= v (/ x 2))";
  ok "(= v (/ x cap))" "(= v (/ x 10))";
  ok "(= v (mod x -3))" "(= v (mod x -3))";
  ok "(> (len xs) 0)" "(> (len xs) 0)";
  ok "(< x (alen a))" "(< x (alen a))";
  ok "(= (. p x) 1)" "(= (. p x) 1)";
  ok "(= v (if b x y))" "(= v (if b x y))";
  ok "(= v (if (< x y) x (+ y 1)))" "(= v (if (< x y) x (+ y 1)))";
  (* logic-transparent prelude functions *)
  ok "(> (List.length xs) 0)" "(> (len xs) 0)";
  ok "(< x (Array.length a))" "(< x (alen a))";
  ok "(= n (String.length s))" "(= n (slen s))";
  ok "(>= (Int.abs x) 0)" "(>= (if (< x 0) (neg x) x) 0)";
  ok "(= v (Int.max x y))" "(= v (if (>= x y) x y))";
  ok "(= v (Int.min x y))" "(= v (if (<= x y) x y))";
  (* pred expansion (06 §2.4) *)
  ok "(pos n)" "(< 0 n)";
  ok "(between 0 cap v)" "(and (<= 0 v) (< v 10))";
  ok "(both b (< x y))" "(and b (< x y))";
  ok "(pos2 x (+ y 1))" "(and (< 0 x) (< 0 (+ y 1)))";
  ok "(pos (len xs))" "(< 0 (len xs))";
  (* the seven refine/bad-pred reasons *)
  bad "(< (List.hd xs) 0)" "program function `List.hd` called in a predicate";
  bad "(f x)" "program function `f` called in a predicate";
  bad "(< fl 0)" "float binder `fl`";
  bad "(= (. p w) (. p w))" "float field `(. p w)`";
  bad "(fpos (. p x))" "float parameter `x`";
  bad "(= (fsum xs) (fsum xs))" "float measure `fsum`";
  ok "(= v (* x y))" "(= v (mul x y))";
  bad "(= v (/ x y))" "non-literal divisor `y` in `(/ x y)`";
  bad "(= v (mod x n))" "non-literal divisor `n` in `(mod x n)`";
  bad "(= (. r f) 0)" "mutable field `(. r f)`";
  bad "(< z 0)" "unbound binder `z`";
  bad "(forall ((i : int)) (< i 0))" "quantifier or lambda";
  bad "(exists ((i : int)) (< i 0))" "quantifier or lambda";
  bad "(= v ((lambda (i) i) 0))" "quantifier or lambda";
  bad "(= v (lambda (i) i))" "quantifier or lambda";
  bad "(= x xs)" "`(= x xs)` compares different sorts";
  bad "(<> b x)" "`(<> b x)` compares different sorts";
  (* hygiene: a pred body sees only its parameters, logic constants, measures and earlier preds *)
  bad "(leaky x)" "unbound binder `y`";
  bad "(self x)" "program function `self` called in a predicate";
  (* outside the grammar, but not one of the seven reasons *)
  bad "(= v (/ x 0))" "`(/ x 0)` is not in the predicate grammar (06 §2.3): the divisor must be a nonzero literal or logic constant";
  bad "(= v (mod x zero))" "`(mod x zero)` is not in the predicate grammar (06 §2.3): the divisor must be a nonzero literal or logic constant";
  bad "(and b)" "`(and b)` is not in the predicate grammar (06 §2.3): expected 2 or more arguments";
  bad "(< b 0)" "`(< b 0)` is not in the predicate grammar (06 §2.3): int operands expected";
  bad "(len x)" "`(len x)` is not in the predicate grammar (06 §2.3): ill-sorted measure application";
  bad "(= (. p y) 0)" "`(. p y)` is not in the predicate grammar (06 §2.3): no field `y` on pt";
  bad "x" "`x` is not in the predicate grammar (06 §2.3): a bool predicate expected";
  bad "(= s \"a\")" "`\"a\"` is not in the predicate grammar (06 §2.3): not a predicate term";
  Run.register "pred: the error points at the offending node" (fun () ->
    let e = sx "(and b (< z 0))" in
    match Pred.parse scope e with
    | Ok _ -> failwith "accepted"
    | Error d -> Run.eq ~show:(fun l -> String.concat "," (List.map string_of_int l)) d.primary.path [ 0; 1; 2; 1 ]);
  (* a later-named argument is not in scope for an earlier one (02 §3.2) *)
  let args : (string option * Logic.sort) list = [ (Some "i", Int); (None, Int); (Some "j", Int) ] in
  let base = { scope with binders = [] } in
  Run.register "pred: an earlier named argument is in scope for a later one" (fun () ->
    let sc = Pred.arg_scope base args 2 ~refined:("w", Int) in
    match Pred.parse sc (sx "(< i w)") with Ok _ -> () | Error d -> failwith d.message);
  Run.register "pred: a later named argument is not in scope for an earlier one" (fun () ->
    let sc = Pred.arg_scope base args 0 ~refined:("w", Int) in
    match Pred.parse sc (sx "(< w j)") with
    | Ok _ -> failwith "j must not be in scope for argument 0"
    | Error d -> Run.eq d.message "unbound binder `j`");
  Run.register "pred: an argument's own name is not in scope for its refinement" (fun () ->
    let sc = Pred.arg_scope base args 0 ~refined:("w", Int) in
    match Pred.parse sc (sx "(< w i)") with
    | Ok _ -> failwith "i must not be in scope for its own refinement"
    | Error d -> Run.eq d.message "unbound binder `i`");
  Run.register "pred: the result sees every named argument" (fun () ->
    let sc = Pred.arg_scope base args 3 ~refined:("r", Int) in
    match Pred.parse sc (sx "(and (< i r) (< r j))") with Ok _ -> () | Error d -> failwith d.message);
  Run.register "pred: the refined binder shadows an outer binder of another sort" (fun () ->
    let sc = Pred.arg_scope scope [] 0 ~refined:("xs", Int) in
    match Pred.parse sc (sx "(< xs 0)") with Ok _ -> () | Error d -> failwith d.message)

let init_hints () =
  Run.register "pred: a recursive or forward pred reference carries a hint" (fun () ->
    match parse "(self x)" with
    | Ok _ -> failwith "accepted"
    | Error d ->
        Run.eq d.message "program function `self` called in a predicate";
        Run.eq (List.map (fun (f : Diag.fix) -> f.title) d.fixes) [ "preds are non-recursive and must be declared before use" ]);
  Run.register "pred: an ordinary program function call has no pred hint" (fun () ->
    match parse "(f x)" with Ok _ -> failwith "accepted" | Error d -> Run.eq (List.length d.fixes) 0)

(* the sugar's lowering: a scope whose [quant] names a measure by
   its key, so each expectation shows the key *)
let init_quant () =
  let qscope =
    { scope with
      binders = ("l", Logic.U "list<pt>") :: ("ps", Logic.U "list<pt>") :: scope.binders;
      quant = Some (fun (q : Pred.quant) -> "%<" ^ q.key ^ ">") }
  in
  ok ~scope:qscope "(forall ((e : pt)) l (<= (. e x) n))" "(%<forall|pt|int|(<= (. %0 x) %1)> l n)";
  (* the same body over other binders has the same key *)
  ok ~scope:qscope "(forall ((q : pt)) ps (<= (. q x) y))" "(%<forall|pt|int|(<= (. %0 x) %1)> ps y)";
  (* parameters: binders and field chains, deduplicated, in first-occurrence order *)
  ok ~scope:qscope "(forall ((e : pt)) l (and (< v (. e x)) (< (. e x) (. p x)) (< v 9)))"
    "(%<forall|pt|int,int|(and (< %1 (. %0 x)) (< (. %0 x) %2) (< %1 9))> l v (. p x))";
  ok ~scope:qscope "(exists ((e : pt)) l (. e ok))" "(%<exists|pt||(. %0 ok)> l)";
  ok ~scope:qscope "(= (sum ((e : pt)) l (+ (. e x) cap)) 0)" "(= (%<sum|pt||(= %s (+ (. %0 x) 10))> l) 0)";
  (* the element shadows a binder of its name *)
  ok ~scope:qscope "(forall ((x : pt)) l (. x ok))" "(%<forall|pt||(. %0 ok)> l)";
  bad ~scope:qscope "(forall ((e : pt)) l (exists ((f : pt)) ps (. f ok)))"
    "nested quantifiers are not supported in v0; declare a measure for the inner one";
  bad ~scope:qscope "(sum ((e : pt)) l (len l))" "the body of `sum` may not mention the list `l` itself; bind what you need to a parameter";
  bad ~scope:qscope "(forall ((e : pt)) x (. e ok))" "`x` is not in the predicate grammar (06 §2.3): a list expected";
  (* a malformed binder list, or no lowering in the scope, stays "quantifier or lambda" *)
  bad ~scope:qscope "(forall ((i : int)) l)" "quantifier or lambda";
  bad "(forall ((e : pt)) l (. e ok))" "quantifier or lambda"
