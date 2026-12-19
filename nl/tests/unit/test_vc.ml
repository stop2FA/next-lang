(* Constraint generation (M5; spec 06 §4-§7): the obligations of small programs, compared as
   surface strings (Logic.to_string for hypotheses, Vc.show for goals). No solver involved. *)
open Nl

let strs = Run.eq ~show:(fun l -> "[" ^ String.concat "; " l ^ "]")

let analyse src =
  let a = Driver.analyse ~file:"t.nl" src in
  match a.tast with
  | Some f -> (f, a.core)
  | None ->
      failwith
        (String.concat "; "
           (List.filter_map (fun (d : Diag.t) -> if Diag.is_error d then Some (d.code ^ ": " ^ d.message) else None) a.diags))

let rec find_fn ?(mp = []) name (ts : Tast.top list) =
  List.find_map
    (function
      | Tast.TFn fs -> Option.map (fun f -> (f, fs, mp)) (List.find_opt (fun (f : Tast.fn) -> f.name = name) fs)
      | TModule { name = m; body; _ } -> find_fn ~mp:(mp @ [ m ]) name body
      | _ -> None)
    ts

let run ?(name = "f") src =
  let f, core = analyse src in
  let ctx = Vc.make ~measures:(Ast.measure_names core) f in
  match find_fn name f.tops with
  | Some (fn, group, mp) ->
      let obs, ks = Vc.check_fn ctx ~mp ~group fn in
      (obs, ks, ctx)
  | None -> failwith ("no fn " ^ name)

let obligations ?name src = let o, _, _ = run ?name src in o
let origins ?name src = List.map (fun (o : Vc.obligation) -> o.origin) (obligations ?name src)
let goals ?name src = List.map (fun (o : Vc.obligation) -> Vc.show o.goal) (obligations ?name src)
let hyps (o : Vc.obligation) = List.map Logic.to_string o.hyps
let only ?name src = match obligations ?name src with [ o ] -> o | l -> failwith (Printf.sprintf "%d obligations" (List.length l))

let has h (o : Vc.obligation) =
  if not (List.mem h (hyps o)) then failwith (Printf.sprintf "hypothesis %s missing from [%s]" h (String.concat "; " (hyps o)))

let lacks h (o : Vc.obligation) = if List.mem h (hyps o) then failwith (Printf.sprintf "unexpected hypothesis %s" h)

let example1 =
  "(type nat {v : int | (<= 0 v)})\n\
   (fn sum-from ((v : (array int)) (i : {i : int | (and (<= 0 i) (<= i (alen v)))})) : int\n\
  \  (decreases (- (alen v) i))\n\
  \  (if (= i (Array.length v))\n\
  \      0\n\
  \      (+ (Array.get! v i) (sum-from v (+ i 1)))))\n"

let example2 ty =
  "(measure sum-of ((l : (list int))) : int\n\
  \  (match l ([] 0) ((:: h t) (+ h (sum-of t)))))\n\
   (type (nelist a) {l : (list a) | (> (len l) 0)})\n\
   (fn mean ((xs : " ^ ty ^ ")) : int\n\
  \  (let ((s (sum-of xs)) (n (List.length xs)))\n\
  \    (/ s n)))\n"

let example3 =
  "(type (nelist a) {l : (list a) | (> (len l) 0)})\n\
   (fn head! ((l : (nelist a))) : a\n\
  \  (match l\n\
  \    ((:: h _) h)\n\
  \    ([] (unreachable))))\n"

let init () =
  Run.register "vc: a divisor gives the / precondition, hypotheses in_range" (fun () ->
    let o = only "(fn f ((x : int) (y : int)) : int (/ x y))" in
    Run.eq o.origin "precondition of argument 2 of /";
    Run.eq o.code "refine/precondition";
    Run.eq (Vc.show o.goal) "(<> y 0)";
    Run.eq (Logic.to_string o.goal) "(not (= y 0))";
    strs (hyps o) [ "(in_range x)"; "(in_range y)" ];
    Run.eq o.expected (Some "{d : int | (<> d 0)}"));
  Run.register "vc: mod has the same precondition; a nonzero literal divisor has none" (fun () ->
    strs (origins "(fn f ((x : int) (y : int)) : int (mod x y))") [ "precondition of argument 2 of mod" ];
    strs (origins "(fn f ((x : int)) : int (+ (/ x 2) (mod x -3)))") []);
  Run.register "vc: a result refinement is the postcondition; guarded arithmetic" (fun () ->
    let o = only "(fn f ((x : int)) : {r : int | (> r x)} (+ x 1))" in
    Run.eq o.origin "postcondition of `f`";
    Run.eq o.code "refine/postcondition";
    Run.eq (Vc.show o.goal) "(> %1 x)";
    strs (hyps o) [ "(in_range x)"; "(in_range %1)"; "(if (in_range (+ x 1)) (= %1 (+ x 1)) true)" ]);
  Run.register "vc: ensures names the result; requires is a hypothesis" (fun () ->
    let o = only "(fn f ((x : int)) : int (requires (> x 0)) (ensures (>= result x)) x)" in
    Run.eq o.origin "postcondition of `f`";
    Run.eq (Vc.show o.goal) "(>= x x)";
    has "(> x 0)" o);
  Run.register "vc: assert is checked, then assumed" (fun () ->
    match obligations "(fn f ((x : int)) : int (do (assert (> x 0)) (/ 10 x)))" with
    | [ a; d ] ->
        Run.eq a.origin "assert";
        Run.eq a.code "refine/violated";
        Run.eq (Vc.show a.goal) "(> x 0)";
        lacks "(> x 0)" a;
        has "(> x 0)" d
    | l -> failwith (string_of_int (List.length l)));
  Run.register "vc: unreachable has goal false; constructor equations at match arms (Example 3)" (fun () ->
    let o = only ~name:"head!" example3 in
    Run.eq o.origin "unreachable arm";
    Run.eq o.code "refine/unreachable";
    Run.eq (Vc.show o.goal) "false";
    has "(> (len l) 0)" o;
    has "(= (len l) 0)" o);
  Run.register "vc: Example 1 origins, decreases at the recursive call" (fun () ->
    let obs = obligations ~name:"sum-from" example1 in
    strs (List.map (fun (o : Vc.obligation) -> o.origin) obs)
      [ "precondition of argument 2 of Array.get!"; "precondition of argument 2 of sum-from";
        "decreases at the call to `sum-from`"; "decreases at the call to `sum-from`" ];
    strs (List.map (fun (o : Vc.obligation) -> Vc.show o.goal) obs)
      [ "(and (<= 0 i) (< i (alen v)))"; "(and (<= 0 %3) (<= %3 (alen v)))"; "(<= 0 (- (alen v) %3))";
        "(< (- (alen v) %3) (- (alen v) i))" ];
    let get = List.nth obs 0 in
    Run.eq get.code "refine/precondition";
    has "(and (<= 0 i) (<= i (alen v)))" get;
    has "(= %1 (alen v))" get;
    has "(not (= i %1))" get;
    Run.eq (List.nth obs 2).code "refine/decreases";
    Run.eq (List.nth obs 3).code "refine/decreases");
  Run.register "vc: (and a b) assumes a in b; (or a b) assumes (not a)" (fun () ->
    let o = only "(fn f ((x : int) (y : int)) : bool (and (<> y 0) (> (/ x y) 1)))" in
    has "(not (= y 0))" o;
    let o = only "(fn f ((x : int) (y : int)) : bool (or (= y 0) (> (/ x y) 1)))" in
    has "(not (= y 0))" o;
    (* the second conjunct of an n-ary and sees both earlier ones *)
    let o = only "(fn f ((x : int) (y : int)) : bool (and (> x 0) (<> y 0) (> (/ x y) 1)))" in
    has "(and (> x 0) (not (= y 0)))" o;
    (* outside the and, nothing of it is known *)
    let o = only "(fn f ((x : int) (y : int)) : int (if (and (<> y 0) (> x 1)) 1 (/ x y)))" in
    lacks "(not (= y 0))" o;
    has "(not (and (not (= y 0)) (> x 1)))" o);
  Run.register "vc: a fact produced in a branch is guarded by the branch condition" (fun () ->
    let o =
      only
        "(fn g ((x : int)) : {r : int | (> r 0)} 1)\n\
         (fn f ((x : int) (y : int)) : int (let ((k (if (> x 0) (g x) 1))) (/ y k)))"
    in
    has "(=> (> x 0) (and (in_range %1) (> %1 0)))" o;
    has "(= k (if (> x 0) %1 1))" o);
  Run.register "vc: the overflow guard on (+ i 1) is a hypothesis, not exactness" (fun () ->
    let o =
      only "(fn f ((i : {i : int | (< i (alen a))}) (a : (array int))) : int (Array.get! a (+ i 1)))"
    in
    Run.eq o.origin "precondition of argument 2 of Array.get!";
    Run.eq (Vc.show o.goal) "(and (<= 0 %1) (< %1 (alen a)))";
    has "(< i (alen a))" o;
    has "(if (in_range (+ i 1)) (= %1 (+ i 1)) true)" o);
  Run.register "vc: selfification of a let whose initialiser is a term; callee postcondition" (fun () ->
    let o = only "(fn f ((x : int) (y : int)) : int (let ((z x)) (/ y z)))" in
    has "(= z x)" o;
    let o =
      only "(fn g ((x : int)) : {r : int | (> r x)} (ensures (> result 0)) (todo \"later\"))\n(fn f ((y : int)) : int (let ((k (g 1))) (/ y k)))"
    in
    has "(> k 1)" o;
    has "(> k 0)" o;
    match (List.find (fun (b : Vc.binder) -> b.name = "k") o.env_excerpt).source with
    | Callee "g" -> ()
    | _ -> failwith "k: source");
  Run.register "vc: Example 2: the hypotheses of the divisor, env sources" (fun () ->
    let o = only ~name:"mean" (example2 "(list int)") in
    Run.eq (Vc.show o.goal) "(<> n 0)";
    has "(>= (len xs) 0)" o;
    has "(= n (len xs))" o;
    has "(if (in_range (sum-of xs)) (= s (sum-of xs)) true)" o;
    strs (List.map (fun (b : Vc.binder) -> b.name) o.env_excerpt) [ "xs"; "s"; "n" ];
    Run.eq o.actual (Some "{n : int | (= n (len xs))}");
    let o = only ~name:"mean" (example2 "(nelist int)") in
    has "(> (len xs) 0)" o);
  Run.register "vc: dependent substitution of earlier arguments; requires of the callee" (fun () ->
    let obs =
      obligations
        "(fn g ((a : int) (b : {b : int | (> b a)})) : int (requires (< a 10)) b)\n(fn f ((x : int)) : int (g 1 x))"
    in
    strs (List.map (fun (o : Vc.obligation) -> o.origin) obs) [ "precondition of argument 2 of g"; "precondition of `g`" ];
    strs (List.map (fun (o : Vc.obligation) -> Vc.show o.goal) obs) [ "(> x 1)"; "(< 1 10)" ]);
  Run.register "vc: refined constructor arguments and record fields are refine/violated" (fun () ->
    let obs =
      obligations
        "(type nat {v : int | (<= 0 v)})\n\
         (type box (record (n : nat)))\n\
         (type t (| (P nat) Q))\n\
         (fn f ((x : int)) : (tuple box t) (tuple {n x} (P x)))"
    in
    strs (List.map (fun (o : Vc.obligation) -> o.origin) obs) [ "field `n` of box"; "argument 1 of constructor P" ];
    List.iter (fun (o : Vc.obligation) -> Run.eq o.code "refine/violated"; Run.eq (Vc.show o.goal) "(<= 0 x)") obs);
  Run.register "vc: record field access assumes the field refinement" (fun () ->
    let o =
      only
        "(type nat {v : int | (<= 0 v)})\n(type box (record (n : nat)))\n(fn f ((b : box) (y : int)) : int (/ y (+ (. b n) 1)))"
    in
    has "(<= 0 (. b n))" o);
  Run.register "vc: a refined mutable cell: every write is checked" (fun () ->
    let o = only "(fn f ((r : (ref {v : int | (> v 0)})) (x : int)) : unit (set! r x))" in
    Run.eq o.origin "write to `r`";
    Run.eq o.code "refine/violated";
    Run.eq (Vc.show o.goal) "(> x 0)");
  Run.register "vc: transparent record measures only inside their module" (fun () ->
    let src =
      "(module M\n\
      \  (type c (record (left : int)))\n\
      \  (measure q ((x : c)) : int (match x ({left} left)))\n\
      \  (fn g ((x : c) (y : int)) : int (/ y (q x))))\n\
       (fn f ((x : M.c) (y : int)) : int (/ y (M.q x)))"
    in
    let inner = only ~name:"g" src in
    has "(= (M.q x) (. x left))" inner;
    let outer = only src in
    List.iter (fun h -> if Run.(try contains h "(. x left)"; true with Failure _ -> false) then failwith h) (hyps outer));
  Run.register "vc: a let with a match initialiser is a κ placeholder" (fun () ->
    let _, ks, _ = run "(fn f ((o : (option int))) : int (let ((k (match o ((Some v) v) (None 0)))) k))" in
    match ks with
    | [ k ] -> Run.eq k.kvar "κ1"
    | l -> failwith (string_of_int (List.length l)));
  Run.register "vc: a later arm knows the earlier unguarded arms did not match" (fun () ->
    let o = only "(fn f ((l : (list int))) : int (match l ([] 0) (_ (/ 10 (List.length l)))))" in
    has "(not (= (len l) 0))" o);
  Run.register "nli: refined signature parses and is used as a precondition" (fun () ->
    (match Nli.parse ~file:"x.nli" "(val get! : (-> (a : (array e)) (i : {i : int | (< i (alen a))}) e))" with
    | Ok [ NVal { name = "get!"; ty = TArrow ([ (Some "a", _); (Some "i", TRefine ("i", _, _)) ], TVar "e"); _ } ] -> ()
    | _ -> failwith "refined .nli val did not parse with its named arguments");
    (* the prelude's refined items (06 §13) come from the .nli files *)
    strs
      (List.map (fun (r : Env.refined) -> r.rname) (Env.refined_prelude ()))
      [ "Array.get!"; "Array.get?"; "Array.init"; "Array.length"; "Array.make"; "Array.of_list"; "Array.set!"; "Bounded.Cache.make"; "Bounded.Queue.make"; "Char.code"; "Decimal.bp-of-req-json"; "Decimal.bp-of-sexp"; "Decimal.bp-of-sql"; "Decimal.bp-of-yojson"; "Decimal.bp-to-req-json"; "Decimal.bp-to-sexp"; "Decimal.bp-to-sql"; "Decimal.bp-to-yojson"; "Decimal.cents-of-pnl?"; "Decimal.cents-of-req-json"; "Decimal.cents-of-sexp"; "Decimal.cents-of-sql"; "Decimal.cents-of-yojson"; "Decimal.cents-to-req-json"; "Decimal.cents-to-sexp"; "Decimal.cents-to-sql"; "Decimal.cents-to-yojson"; "Decimal.compare-bp"; "Decimal.compare-cents"; "Decimal.compare-micros"; "Decimal.compare-pnl"; "Decimal.compare-ticks"; "Decimal.div-ceil"; "Decimal.div-floor"; "Decimal.equal-bp"; "Decimal.equal-cents"; "Decimal.equal-micros"; "Decimal.equal-pnl"; "Decimal.equal-ticks"; "Decimal.format"; "Decimal.gen-bp"; "Decimal.gen-cents"; "Decimal.gen-micros"; "Decimal.gen-pnl"; "Decimal.gen-ticks"; "Decimal.hash-fold-bp"; "Decimal.hash-fold-cents"; "Decimal.hash-fold-micros"; "Decimal.hash-fold-pnl"; "Decimal.hash-fold-ticks"; "Decimal.micros-of-req-json"; "Decimal.micros-of-sexp"; "Decimal.micros-of-sql"; "Decimal.micros-of-yojson"; "Decimal.micros-to-req-json"; "Decimal.micros-to-sexp"; "Decimal.micros-to-sql"; "Decimal.micros-to-yojson"; "Decimal.mul-bp"; "Decimal.mul-bp-ticks"; "Decimal.mul-div-floor"; "Decimal.notional"; "Decimal.parse-bp?"; "Decimal.parse-cents?"; "Decimal.parse-micros?"; "Decimal.parse-pnl?"; "Decimal.parse-ticks?"; "Decimal.pnl-of-cents"; "Decimal.pnl-of-req-json"; "Decimal.pnl-of-sexp"; "Decimal.pnl-of-sql"; "Decimal.pnl-of-yojson"; "Decimal.pnl-to-req-json"; "Decimal.pnl-to-sexp"; "Decimal.pnl-to-sql"; "Decimal.pnl-to-yojson"; "Decimal.pp-bp"; "Decimal.pp-cents"; "Decimal.pp-micros"; "Decimal.pp-pnl"; "Decimal.pp-ticks"; "Decimal.ticks-of-req-json"; "Decimal.ticks-of-sexp"; "Decimal.ticks-of-sql"; "Decimal.ticks-of-yojson"; "Decimal.ticks-to-req-json"; "Decimal.ticks-to-sexp"; "Decimal.ticks-to-sql"; "Decimal.ticks-to-yojson"; "Decimal.to-string-bp"; "Decimal.to-string-cents"; "Decimal.to-string-micros"; "Decimal.to-string-pnl"; "Decimal.to-string-ticks"; "Eio.Disk.make"; "Eio.Fiber.map"; "Eio.Flight.make"; "Eio.Flow.read-exact"; "Eio.Flow.read-some"; "Eio.Path.load-max"; "Eio.Path.read-range"; "Eio.Semaphore.make"; "Https.Test.response"; "Https.with-max-body"; "Https.with-quota"; "Iarray.get!"; "Iarray.get?"; "Iarray.init"; "Iarray.length"; "Iarray.of_list"; "List.length"; "List.rev"; "Mutex.new"; "Par.for"; "Par.with_pool"; "Quota.limit"; "Quota.make"; "Quota.remaining"; "Quota.spend"; "Stream.make"; "String.length"; "String.to_list"; "Ui.delay"; "Ui.every"; "Ui.with-timeout-ms"; "Web.serve"; "Web.serve-flow"; "Web.serve-stdio" ];
    let o = only "(fn f ((a : (array int))) : int (Array.get! a 7))" in
    Run.eq o.origin "precondition of argument 2 of Array.get!";
    Run.eq (Vc.show o.goal) "(and (<= 0 7) (< 7 (alen a)))";
    (* a result refinement is a callee postcondition: Char.code is a byte *)
    let o = only "(fn f ((c : char)) : int (let ((n (Char.code c))) (/ 1 (- 256 n))))" in
    has "(and (<= 0 n) (<= n 255))" o);
  (* constructor facts: internal, beside the hypotheses *)
  let cfs (o : Vc.obligation) =
    List.map
      (fun (c : Vc.ctor_fact) ->
        Printf.sprintf "%s = (%s%s) : %s" (Logic.term_to_string c.cf_v) c.cf_ctor
          (String.concat "" (List.map (fun t -> " " ^ Logic.term_to_string t) c.cf_args))
          (Logic.sort_name c.cf_sort))
      o.cfacts
  in
  Run.register "param: constructor facts at a match arm" (fun () ->
    let o = only "(fn f ((l : (list int))) : int (match l ([] 0) ((:: h t) (/ 10 h))))" in
    strs (cfs o) [ "l = (:: h t) : list<int>" ]);
  Run.register "param: a wildcard after (:: h t) gets a [] fact" (fun () ->
    let o = only "(fn f ((l : (list int)) (d : int)) : int (match l ((:: h t) 1) (_ (/ 10 d))))" in
    strs (cfs o) [ "l = ([]) : list<int>" ]);
  Run.register "param: constructor facts at a list literal and a constructor" (fun () ->
    let o = only "(fn f ((d : int)) : int (let ((xs [1 d]) (o (Some d))) (/ 10 d)))" in
    strs (cfs o) [ "%1 = ([]) : list<int>"; "%2 = (:: d %1) : list<int>"; "xs = (:: 1 %2) : list<int>"; "o = (Some d) : option<int>" ]);
  Run.register "param: the facts of a match join reach its kappa clauses" (fun () ->
    let _, ks, _ = run "(fn f ((l : (list int))) : int (let ((n (match l ([] 0) ((:: h t) h)))) n))" in
    match ks with
    | [ k ] ->
        strs
          (List.map (fun (c : Vc.kclause) -> string_of_int (List.length c.cfacts)) k.kclauses)
          [ "1"; "1" ]
    | _ -> failwith (Printf.sprintf "%d kappas" (List.length ks)));
  let fixture n = Run.read ("nl/tests/unit/refine/" ^ n ^ ".nl") in
  Run.register "param: an unapplied parametric measure leaves the obligations as without it" (fun () ->
    let shape src =
      let obs, ks, _ = run ~name:"insert" src in
      List.map
        (fun (o : Vc.obligation) ->
          String.concat " | " (o.origin :: Logic.to_obligation o.goal :: List.map Logic.to_obligation o.hyps))
        obs
      @ List.map (fun (k : Vc.kconstraint) -> String.concat " | " (k.kvar :: List.map Logic.to_obligation k.khyps)) ks
    in
    let a = shape (fixture "ex4") and b = shape (fixture "param/ex4-extra-measure") in
    if a = [] then failwith "no obligations";
    strs b a);
  (* Measax instances *)
  let all_le = "(measure all_le ((l : (list int)) (k : int)) : bool (match l ([] true) ((:: h t) (and (<= h k) (all_le t k)))))\n" in
  let measax ?(mp = []) ctx (o : Vc.obligation) =
    List.map Logic.to_obligation (Measax.instances (Vc.lift ctx) ~mp ~abstract:(Vc.abstract ctx) ~decls:o.decls o.cfacts o.hyps o.goal)
  in
  Run.register "measax: instances on the occurring term, rounds in order, through an alias" (fun () ->
    let obs, _, ctx =
      run (all_le ^ "(fn f ((k : int)) : (list int) (ensures (all_le result k)) (let ((xs [1 2]) (ys xs)) ys))")
    in
    match obs with
    | [ o ] ->
        strs (measax ctx o)
          [ "(<=> (all_le ys k) (and (<= 1 k) (all_le %2 k)))"; "(<=> (all_le %2 k) (and (<= 2 k) (all_le %1 k)))"; "(<=> (all_le %1 k) true)" ];
        (* a pure function of its arguments *)
        strs (measax ctx o) (measax ctx o)
    | l -> failwith (Printf.sprintf "%d obligations" (List.length l)));
  Run.register "measax: nothing without a parametric application" (fun () ->
    let obs, _, ctx = run (all_le ^ "(fn f ((l : (list int))) : int (match l ([] 0) ((:: h t) (/ 10 h))))") in
    List.iter (fun o -> strs (measax ctx o) []) obs)
