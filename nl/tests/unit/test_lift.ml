(* Measure lifting, automatic measures, record equations (M5; spec 06 §3.1-§3.3)
   and variance. Props are compared as surface strings. *)
open Nl

let strs = Run.eq ~show:(fun l -> "[" ^ String.concat "; " l ^ "]")
let show ps = List.map Logic.to_string ps

let analyse src =
  let a = Driver.analyse ~file:"t.nl" src in
  match a.tast with
  | Some f -> (f, a.core)
  | None ->
      failwith
        (String.concat "; "
           (List.filter_map (fun (d : Diag.t) -> if Diag.is_error d then Some (d.code ^ ": " ^ d.message) else None) a.diags))

let lift src =
  let f, core = analyse src in
  Lift.make ~measures:(Ast.measure_names core) f

let v = Logic.Var "v"
let x n = Logic.Var n
let u s = Logic.U s
let sum_of = "(measure sum-of ((l : (list int))) : int\n  (match l ([] 0) ((:: h t) (+ h (sum-of t)))))\n"

let tree =
  "(type (tree a) (| Leaf (Node (tree a) a (tree a))))\n\
   (measure size ((t : (tree a))) : int\n\
  \  (match t (Leaf 0) ((Node l _ r) (+ 1 (+ (size l) (size r))))))\n"

(* Example 6 (06 §13) without send-two, with the [nat] alias it uses declared first. *)
let example6 =
  "(type nat {v : int | (<= 0 v)})\n\
   (module Conn\n\
  \  (sig\n\
  \    (type opened)\n\
  \    (type closed)\n\
  \    (type (conn s))\n\
  \    (measure quota ((c : (conn opened))) : int)\n\
  \    (invariant ((c : (conn opened))) (<= 0 (quota c)))\n\
  \    (val connect : (-> (host : string) (q : nat) {c : (conn opened) | (= (quota c) q)}))\n\
  \    (val send : (-> (c : {c : (conn opened) | (> (quota c) 0)}) (msg : string)\n\
  \                    {c2 : (conn opened) | (= (quota c2) (- (quota c) 1))}))\n\
  \    (val close : (-> (c : (conn opened)) (conn closed))))\n\
  \  (type opened (| Opened))\n\
  \  (type closed (| Closed))\n\
  \  (type (conn s) (record (host : string) (left : nat)))\n\
  \  (measure quota ((c : (conn s))) : int (match c ({left} left)))\n\
  \  (fn connect ((host : string) (q : nat)) : {c : (conn opened) | (= (quota c) q)}\n\
  \    {host host left q})\n\
  \  (fn send ((c : {c : (conn opened) | (> (quota c) 0)}) (msg : string))\n\
  \    : {c2 : (conn opened) | (= (quota c2) (- (quota c) 1))}\n\
  \    {c with left (- (. c left) 1)})\n\
  \  (fn close ((c : (conn opened))) : (conn closed)\n\
  \    {host (. c host) left (. c left)}))\n"

let variances src name =
  let f, _ = analyse src in
  let t = Variance.table (Tydefs.make f) in
  let p = match String.rindex_opt name '.' with
    | Some i -> { Ty.modpath = String.split_on_char '.' (String.sub name 0 i); name = String.sub name (i + 1) (String.length name - i - 1) }
    | None -> { Ty.modpath = []; name }
  in
  List.map (function Variance.Co -> "Co" | Inv -> "Inv") (Variance.of_type t p)

let init () =
  Run.register "lift: (:: h t) gives the len equation" (fun () ->
    let env = lift "" in
    strs (show (Lift.ctor_eqs env ~ctor:"::" ~result_sort:(u "list<int>") ~v ~args:[ x "h"; x "t" ]))
      [ "(= (len v) (+ 1 (len t)))" ]);
  Run.register "lift: [] gives (= (len v) 0)" (fun () ->
    strs (show (Lift.ctor_eqs (lift "") ~ctor:"[]" ~result_sort:(u "list<string>") ~v ~args:[])) [ "(= (len v) 0)" ]);
  Run.register "lift: a user measure over (list int) gets its equations" (fun () ->
    let env = lift sum_of in
    strs (show (Lift.ctor_eqs env ~ctor:"::" ~result_sort:(u "list<int>") ~v ~args:[ x "h"; x "t" ]))
      [ "(= (len v) (+ 1 (len t)))"; "(= (sum-of v) (+ h (sum-of t)))" ];
    strs (show (Lift.ctor_eqs env ~ctor:"[]" ~result_sort:(u "list<int>") ~v ~args:[]))
      [ "(= (len v) 0)"; "(= (sum-of v) 0)" ];
    (* sum-of is over (list int) only *)
    strs (show (Lift.ctor_eqs env ~ctor:"[]" ~result_sort:(u "list<bool>") ~v ~args:[])) [ "(= (len v) 0)" ]);
  Run.register "lift: is-Some / is-None at constructors and matches" (fun () ->
    let env = lift "" in
    strs (show (Lift.ctor_eqs env ~ctor:"Some" ~result_sort:(u "option<int>") ~v ~args:[ x "a" ]))
      [ "(is-Some v)"; "(not (is-None v))" ];
    strs (show (Lift.match_hyps env ~scrutinee:(x "o") ~sort:(u "option<int>") ~ctor:"None" ~args:[]))
      [ "(is-None o)"; "(not (is-Some o))" ]);
  Run.register "lift: match on a list instantiates for the scrutinee" (fun () ->
    strs (show (Lift.match_hyps (lift "") ~scrutinee:(x "xs") ~sort:(u "list<int>") ~ctor:"::" ~args:[ x "y"; x "ys" ]))
      [ "(= (len xs) (+ 1 (len ys)))" ]);
  Run.register "lift: non-negativity for len, not for sum-of" (fun () ->
    let env = lift sum_of in
    strs (show (Lift.auto_measures env (x "l") (u "list<int>"))) [ "(>= (len l) 0)" ];
    strs (show (Lift.auto_measures env (x "a") (u "array<int>"))) [ "(>= (alen a) 0)" ];
    strs (show (Lift.auto_measures env (x "a") (u "iarray<char>"))) [ "(>= (alen a) 0)" ];
    strs (show (Lift.auto_measures env (x "s") Logic.(U "string"))) [ "(>= (slen s) 0)" ];
    strs (show (Lift.auto_measures env (x "n") Logic.Int)) []);
  Run.register "lift: (len t) in a measure body is the prelude len; elsewhere it is unbound" (fun () ->
    let src =
      "(measure first ((l : (list int))) : int (match l ([] 0) ((:: h _) h)))\n\
       (measure sorted ((l : (list int))) : bool\n\
      \  (match l ([] true) ((:: h t) (and (sorted t) (or (= (len t) 0) (<= h (first t)))))))\n"
    in
    strs (show (Lift.ctor_eqs (lift src) ~ctor:"::" ~result_sort:(u "list<int>") ~v ~args:[ x "h"; x "t" ]))
      [ "(= (len v) (+ 1 (len t)))"; "(= (first v) h)"; "(<=> (sorted v) (and (sorted t) (or (= (len t) 0) (<= h (first t)))))" ];
    let a = Driver.analyse ~file:"t.nl" "(fn f ((t : (list int))) : int (len t))\n" in
    strs (List.filter_map (fun (d : Diag.t) -> if Diag.is_error d then Some (d.code ^ ": " ^ d.message) else None) a.diags)
      [ "type/unbound: unbound name len" ]);
  Run.register "lift: alen and slen have no constructor equations" (fun () ->
    strs (show (Lift.ctor_eqs (lift "") ~ctor:"::" ~result_sort:(u "list<string>") ~v ~args:[ x "h"; x "t" ]))
      [ "(= (len v) (+ 1 (len t)))" ]);
  Run.register "lift: a tree size measure: equations, is-C, non-negativity" (fun () ->
    let env = lift tree in
    strs (show (Lift.auto_measures env (x "t") (u "tree<int>"))) [ "(>= (size t) 0)" ];
    strs (show (Lift.ctor_eqs env ~ctor:"Node" ~result_sort:(u "tree<int>") ~v ~args:[ x "l"; x "k"; x "r" ]))
      [ "(= (size v) (+ 1 (+ (size l) (size r))))"; "(is-Node v)"; "(not (is-Leaf v))" ];
    strs (show (Lift.ctor_eqs env ~ctor:"Leaf" ~result_sort:(u "tree<bool>") ~v ~args:[]))
      [ "(= (size v) 0)"; "(is-Leaf v)"; "(not (is-Node v))" ]);
  Run.register "lift: non-negativity needs every arm" (fun () ->
    let env =
      lift
        "(measure m1 ((l : (list int))) : int (match l ([] 0) ((:: _ t) (- (m1 t) 1))))\n\
         (measure m2 ((l : (list int))) : int (match l ([] 2) ((:: _ t) (+ (m2 t) (List.length t)))))\n\
         (measure m3 ((l : (list int))) : int (match l ([] -1) ((:: _ t) (+ 1 (m3 t)))))\n\
         (measure m4 ((l : (list int))) : int (match l ([] 0) ((:: _ t) (+ (m2 t) (+ 3 (m4 t))))))"
    in
    strs (show (Lift.auto_measures env (x "l") (u "list<int>")))
      [ "(>= (len l) 0)"; "(>= (m2 l) 0)"; "(>= (m4 l) 0)" ]);
  Run.register "lift: Example 6 quota is transparent at a binder" (fun () ->
    let env = lift example6 in
    strs (show (Lift.transparent_eqs env (x "c") (u "Conn.conn<Conn.opened>"))) [ "(= (Conn.quota c) (. c left))" ];
    strs (show (Lift.transparent_eqs env (x "n") Logic.Int)) []);
  Run.register "lift: a recursive measure is not transparent (a mutable-field measure is refine/bad-measure)" (fun () ->
    let env =
      lift
        "(type cell (record (mutable n : int) (k : int)))\n\
         (measure ck ((c : cell)) : int (match c ({k} (+ k 1))))"
    in
    strs (show (Lift.transparent_eqs env (x "c") (u "cell"))) [ "(= (ck c) (+ (. c k) 1))" ]);
  Run.register "lift: record construction and update equations, mutable fields never" (fun () ->
    let env = lift "(type pt (record (x : int) (mutable y : int) (ok : bool) (w : float)))" in
    strs
      (show (Lift.record_construct env ~v ~sort:(u "pt") [ ("ok", Logic.Prop True); ("y", Num 2); ("x", Num 1); ("w", x "f") ]))
      [ "(= (. v x) 1)"; "(<=> (. v ok) true)" ];
    strs (show (Lift.record_update env ~v ~r:(x "r") ~sort:(u "pt") [ ("x", x "e") ]))
      [ "(= (. v x) e)"; "(<=> (. v ok) (. r ok))" ];
    strs (show (Lift.record_update env ~v ~r:(x "r") ~sort:(u "pt") [ ("ok", x "b"); ("y", Num 0) ]))
      [ "(= (. v x) (. r x))"; "(<=> (. v ok) b)" ]);
  Run.register "lift: the predicate scope names measures, is-C and fields" (fun () ->
    let env = lift tree in
    let sc = Lift.scope env ~mp:[] ~binders:[ ("t", u "tree<int>") ] in
    let sx s = match (List.hd (Reader.read_string ~file:"t" ("(_ " ^ s ^ ")")).tops).form.node with
      | List (_, [ _; e ]) -> e | _ -> failwith "sx" in
    match Pred.parse sc (sx "(and (is-Node t) (> (size t) 0))") with
    | Ok p -> Run.eq (Logic.to_string p) "(and (is-Node t) (> (size t) 0))"
    | Error d -> failwith d.message);
  Run.register "variance: prelude types" (fun () ->
    strs (variances "" "list") [ "Co" ];
    strs (variances "" "option") [ "Co" ];
    strs (variances "" "result") [ "Co"; "Co" ];
    strs (variances "" "iarray") [ "Co" ];
    strs (variances "" "ref") [ "Inv" ];
    strs (variances "" "array") [ "Inv" ]);
  Run.register "variance: user types" (fun () ->
    strs (variances "(type (box a) (record (mutable v : a)))" "box") [ "Inv" ];
    strs (variances "(type (pair a) (tuple a a))" "pair") [ "Co" ];
    strs (variances "(type (t a) (| (A (-> a int))))" "t") [ "Inv" ];
    strs (variances "(type (t a) (| (A (-> int a))))" "t") [ "Co" ];
    strs (variances "(type (t a b) (| (A (ref a)) (B (list b))))" "t") [ "Inv"; "Co" ];
    strs (variances tree "tree") [ "Co" ];
    (* recursion through an invariant position *)
    strs (variances "(type (s a) (| E (C (array (s a)))))" "s") [ "Inv" ];
    (* mutual recursion: the parameter of type [b] reaches an arrow argument through type [a] *)
    strs (variances "(type (a x) (| (A (b x)) (F (-> x int))) (and (b y) (| (B (a y)))))" "b") [ "Inv" ];
    (* a type its signature makes abstract is invariant *)
    strs (variances example6 "Conn.conn") [ "Inv" ])

(* Names in measure arm bodies resolve by binding, not spelling. [lift_as] lifts plain fns as measures,
   so a body the validator would reject still reaches Lift. *)
let lift_as names src =
  let f, _ = analyse src in
  Lift.make ~measures:names f

let sx s =
  match (List.hd (Reader.read_string ~file:"t" ("(_ " ^ s ^ ")")).tops).form.node with
  | List (_, [ _; e ]) -> e
  | _ -> failwith "sx"

let init_shadowing_params () =
  Run.register "lift: a program fn spelled len is not the len measure" (fun () ->
    let env =
      lift_as [ [ "m" ] ]
        "(fn len ((l : (list int))) : int -5)\n(fn m ((l : (list int))) : int (match l ([] 0) ((:: _ t) (len t))))"
    in
    strs (show (Lift.ctor_eqs env ~ctor:"::" ~result_sort:(u "list<int>") ~v ~args:[ x "h"; x "t" ]))
      [ "(= (len v) (+ 1 (len t)))" ];
    strs (show (Lift.auto_measures env (x "z") (u "list<int>"))) [ "(>= (len z) 0)" ]);
  Run.register "lift: a pattern variable spelled len is not the len measure" (fun () ->
    let env =
      lift_as [ [ "m" ] ]
        "(type w (| (W (-> (list int) int) (list int))))\n(fn m ((x : w)) : int (match x ((W len l) (len l))))"
    in
    strs (show (Lift.ctor_eqs env ~ctor:"W" ~result_sort:(u "w") ~v ~args:[ x "f"; x "l" ])) [ "(is-W v)" ];
    strs (show (Lift.auto_measures env (x "z") (u "w"))) []);
  Run.register "lift: the parameter shadows a logic constant; unshadowed constants still count" (fun () ->
    let env =
      lift
        "(val n : int 3)\n(measure m ((n : (list int))) : int (match n (_ (len n))))\n\
         (measure k ((l : (list int))) : int (match l (_ n)))"
    in
    strs (show (Lift.auto_measures env (x "z") Logic.Int)) [];
    strs (show (Lift.auto_measures env (x "z") (u "list<int>"))) [ "(>= (len z) 0)"; "(>= (m z) 0)"; "(>= (k z) 0)" ];
    strs (show (Lift.ctor_eqs env ~ctor:"[]" ~result_sort:(u "list<int>") ~v ~args:[])) [ "(= (len v) 0)"; "(= (m v) (len v))"; "(= (k v) 3)" ]);
  Run.register "lift: List.length is the prelude len even where a module declares len" (fun () ->
    let env =
      lift
        "(module M\n\
        \  (measure len ((l : (list int))) : int (match l ([] 0) ((:: h t) (+ h (len t)))))\n\
        \  (measure k ((l : (list int))) : int (match l ([] 0) ((:: _ t) (+ 1 (List.length t))))))"
    in
    strs (show (Lift.ctor_eqs env ~ctor:"::" ~result_sort:(u "list<int>") ~v ~args:[ x "h"; x "t" ]))
      [ "(= (len v) (+ 1 (len t)))"; "(= (M.len v) (+ h (M.len t)))"; "(= (M.k v) (+ 1 (len t)))" ];
    let sc = Lift.scope env ~mp:[ "M" ] ~binders:[ ("xs", u "list<int>") ] in
    (match Pred.parse sc (sx "(= (List.length xs) (len xs))") with
    | Ok p -> Run.eq (Logic.to_string p) "(= (len xs) (M.len xs))"
    | Error d -> failwith d.message);
    let top = Lift.scope env ~mp:[] ~binders:[ ("xs", u "list<int>") ] in
    match Pred.parse top (sx "(= (len xs) (M.len xs))") with
    | Ok p -> Run.eq (Logic.to_string p) "(= (len xs) (M.len xs))"
    | Error d -> failwith d.message);
  Run.register "variance: a user type spelled option is not the prelude's" (fun () ->
    strs (variances "(type (option a) (record (mutable c : a)))" "option") [ "Inv" ]);
  (* parametric measures *)
  let ex4 = Run.read "nl/tests/unit/refine/ex4.nl" in
  Run.register "param: n=0 measures give plain constructor equations" (fun () ->
    let env = lift ex4 in
    strs (show (Lift.ctor_eqs env ~ctor:"::" ~result_sort:(u "list<int>") ~v ~args:[ x "h"; x "t" ]))
      [ "(= (len v) (+ 1 (len t)))"; "(= (first v) h)"; "(<=> (sorted v) (and (sorted t) (or (= (len t) 0) (<= h (first t)))))" ];
    strs (show (Lift.ctor_eqs env ~ctor:"[]" ~result_sort:(u "list<int>") ~v ~args:[])) [ "(= (len v) 0)"; "(= (first v) 0)"; "(<=> (sorted v) true)" ]);
  let all_le = "(measure all_le ((l : (list int)) (k : int)) : bool (match l ([] true) ((:: h t) (and (<= h k) (all_le t k)))))\n" in
  Run.register "param: arity of a parametric measure" (fun () ->
    let env = lift (all_le ^ sum_of) in
    Run.eq (Lift.param_arity env [ "all_le" ]) 1;
    Run.eq (Lift.param_arity env [ "sum-of" ]) 0;
    Run.eq (Lift.param_arity env [ "len" ]) 0;
    Run.eq (Lift.param_arity env [ "nope" ]) 0);
  Run.register "param: no equation at the constructor for n >= 1" (fun () ->
    let env = lift all_le in
    strs (show (Lift.ctor_eqs env ~ctor:"::" ~result_sort:(u "list<int>") ~v ~args:[ x "h"; x "t" ])) [ "(= (len v) (+ 1 (len t)))" ];
    strs (show (Lift.match_hyps env ~scrutinee:v ~sort:(u "list<int>") ~ctor:"[]" ~args:[])) [ "(= (len v) 0)" ];
    (* nor a non-negativity fact at a binder *)
    strs (show (Lift.auto_measures env v (u "list<int>"))) [ "(>= (len v) 0)" ]);
  Run.register "param: arm_eq substitutes the extra arguments" (fun () ->
    let env = lift all_le in
    let eq c args = Option.map Logic.to_string (Lift.arm_eq env ~measure:[ "all_le" ] ~ctor:c ~sort:(u "list<int>") ~v ~args ~extra:[ x "b" ]) in
    Run.eq ~show:(Option.value ~default:"None") (eq "::" [ x "h"; x "t" ]) (Some "(<=> (all_le v b) (and (<= h b) (all_le t b)))");
    Run.eq ~show:(Option.value ~default:"None") (eq "[]" []) (Some "(<=> (all_le v b) true)"));
  Run.register "param: arm_eq at n = 0 is the constructor equation" (fun () ->
    let env = lift sum_of in
    Run.eq ~show:(Option.value ~default:"None")
      (Option.map Logic.to_string (Lift.arm_eq env ~measure:[ "sum-of" ] ~ctor:"::" ~sort:(u "list<int>") ~v ~args:[ x "h"; x "t" ] ~extra:[]))
      (Some "(= (sum-of v) (+ h (sum-of t)))"));
  Run.register "param: arm_eq is None for a guarded or refutable arm" (fun () ->
    let env =
      lift "(measure g ((l : (list int)) (k : int)) : int (match l ([] 0) ((:: h t) (when (> h 0)) k) ((:: _ t) (g t k))))\n"
    in
    Run.eq (Lift.arm_eq env ~measure:[ "g" ] ~ctor:"::" ~sort:(u "list<int>") ~v ~args:[ x "h"; x "t" ] ~extra:[ x "b" ]) None);
  Run.register "param: a parametric measure parses with its extras" (fun () ->
    let env = lift all_le in
    let sc = Lift.scope env ~mp:[] ~binders:[ ("l", u "list<int>"); ("n", Logic.Int) ] in
    let sx s =
      match (List.hd (Reader.read_string ~file:"t" ("(_ " ^ s ^ ")")).tops).form.node with List (_, [ _; e ]) -> e | _ -> failwith "sx"
    in
    (match Pred.parse sc (sx "(all_le l (+ n 1))") with
    | Ok p -> Run.eq (Logic.to_string p) "(all_le l (+ n 1))"
    | Error d -> failwith d.message);
    match Pred.parse sc (sx "(all_le l n n)") with
    | Ok _ -> failwith "accepted"
    | Error d -> Run.eq d.message "measure `all_le` takes 1 extra argument")

