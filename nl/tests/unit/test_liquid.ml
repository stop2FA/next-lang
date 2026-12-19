(* Liquid inference and ranked fixes (M5; spec 06 §4.3, §10, §13 Examples 4 and 5): κs at
   join points, lambdas and polymorphic calls solved by iterative weakening over Q; qualifiers enter
   Q; the weakening bound; the 06 §10 fixes; intermediate values shown as what they stand for.
   Needs z3; skipped when it is not on PATH. *)
open Nl

let z3_available () = Sys.command "command -v z3 >/dev/null 2>&1" = 0

let with_cache f =
  let dir = Testlib.temp_file "nlliquid" "" in
  Sys.remove dir;
  Sys.mkdir dir 0o755;
  let old = Sys.getenv_opt "XDG_CACHE_HOME" in
  Unix.putenv "XDG_CACHE_HOME" dir;
  Fun.protect f ~finally:(fun () -> Unix.putenv "XDG_CACHE_HOME" (Option.value old ~default:""))

let reg name f =
  Run.register name (fun () -> if not (z3_available ()) then print_endline "  (skipped: z3 not on PATH)" else with_cache f)

let fixture n = Run.read ("nl/tests/unit/refine/" ^ n ^ ".nl")
let strs = Run.eq ~show:(fun l -> "[" ^ String.concat "; " l ^ "]")
let codes ?file src = Testlib.refine_codes ?file src
let messages src = List.map (fun (d : Diag.t) -> d.message) (Testlib.refine_diags src)

let one ?file src =
  match Testlib.refine_diags ?file src with
  | [ d ] -> d
  | ds -> failwith (Printf.sprintf "expected one diagnostic, got [%s]" (String.concat "; " (List.map (fun (d : Diag.t) -> d.code ^ ": " ^ d.message) ds)))

let kinds (d : Diag.t) = List.map (fun (f : Diag.fix) -> Option.value f.kind ~default:"-") d.fixes

(* The κs of fn [name] of [src], solved: (kvar, kbinder, refinement) and the stats. *)
let solve ?(name = "f") src =
  let a = Driver.analyse ~file:"t.nl" src in
  let f = match a.tast with Some f -> f | None -> failwith "does not typecheck" in
  let ctx = Vc.make ~measures:(Ast.measure_names a.core) f in
  let fn =
    List.find_map (function Tast.TFn fs -> List.find_opt (fun (g : Tast.fn) -> g.name = name) fs | _ -> None) f.tops |> Option.get
  in
  let _, ks = Vc.check_fn ctx fn in
  match Solver.start () with
  | Error `Missing -> failwith "no z3"
  | Ok s ->
      Fun.protect
        ~finally:(fun () -> Solver.stop s)
        (fun () ->
          let sol, stats = Liquid.solve s ~rlimit:Solver.default_rlimit ks in
          (List.map (fun (k : Vc.kconstraint) -> (k.kvar, k.kbinder, Vc.show (Liquid.refinement sol k.kvar))) ks, stats, ks))

let qualified =
  "(fn f ((o : (option int)) (x : int)) : {r : int | (> r x)} (requires (< x 100))\n\
  \  (let ((k (match o ((Some _) (+ x 2)) (None (+ x 3))))) (- k 1)))\n"

let qualifier = "(qualifier gt1 ((v : int) (y : int)) (> v (+ y 1)))\n"

let init () =
  reg "liquid: Example 5 proves: (list digit) is kept through :: and Ok" (fun () ->
    strs (codes ~file:"ex5.nl" (fixture "ex5")) [];
    (* without the digit guard the element is not a digit *)
    let src = Str.global_replace (Str.regexp_string "(if (and (<= 0 d) (<= d 9))") "(if (<= 0 d)" (fixture "ex5") in
    strs (codes src) [ "refine/postcondition" ]);
  reg "liquid: Example 4 proves: the signature's strengthening and the if join point" (fun () ->
    strs (codes ~file:"ex4.nl" (fixture "ex4")) [];
    (* without the disjunction about first the recursive arm does not go through *)
    let weak =
      Str.global_replace
        (Str.regexp_string "(or (= (first v) x)\n                               (and (> (len l) 0) (= (first v) (first l))))")
        "true" (fixture "ex4")
    in
    if weak = fixture "ex4" then failwith "the fixture did not change";
    strs (codes weak) [ "refine/postcondition" ]);
  reg "liquid: a let with a match initialiser gets the join refinement" (fun () ->
    let src = "(fn f ((b : bool)) : int (let ((y (match b (true 1) (false 2)))) y))" in
    let ks, _, _ = solve src in
    strs (List.map (fun (k, b, r) -> k ^ " " ^ b ^ " " ^ r) ks) [ "κ1 y (and (<> y 0) (> y 0) (>= y 0) (>= y 1))" ];
    (* the join refinement proves what neither arm's value alone is known to be afterwards *)
    strs (codes "(fn f ((o : (option int)) (n : {n : int | (> n 0)})) : int (let ((k (match o ((Some _) n) (None 1)))) (/ 10 k)))") [];
    strs (codes "(fn f ((o : (option int)) (n : int)) : int (let ((k (match o ((Some _) n) (None 1)))) (/ 10 k)))")
      [ "refine/precondition" ]);
  reg "liquid: qualifier declarations enter Q" (fun () ->
    strs (codes qualified) [ "refine/postcondition" ];
    strs (codes (qualifier ^ qualified)) [];
    let ks, _, _ = solve (qualifier ^ qualified) in
    match ks with
    | [ (_, "k", r) ] -> Run.contains r "(> k (+ x 1))"
    | _ -> failwith "one κ expected");
  reg "liquid: weakening stays within |Q|·|κ| steps" (fun () ->
    let src =
      qualifier
      ^ "(fn f ((o : (option int)) (x : {x : int | (> x 0)}) (l : (list int))) : int\n\
        \  (let ((k (match o ((Some _) x) (None 1)))\n\
        \        (g (lambda ((y : int)) (+ y 1)))\n\
        \        (m (match l ([] 2) ((:: _ _) (g k)))))\n\
        \    (/ m k)))"
    in
    let ks, st, _ = solve src in
    if st.kappas < 3 then failwith (Printf.sprintf "%d κs" st.kappas);
    if st.steps > st.qmax * st.kappas then failwith (Printf.sprintf "%d steps > %d·%d" st.steps st.qmax st.kappas);
    if st.steps > st.candidates then failwith "more steps than candidates";
    if st.passes > st.steps + 1 then failwith "more passes than steps + 1";
    if st.steps = 0 then failwith "nothing was weakened";
    Run.eq (List.length ks) st.kappas;
    strs (codes src) []);
  reg "liquid: a let-bound lambda's parameter is inferred from its calls; an escaping one is true" (fun () ->
    strs (codes "(fn f ((x : {x : int | (> x 0)})) : int (let ((g (lambda ((y : int)) (/ 10 y)))) (g x)))") [];
    strs (codes "(fn f ((x : {x : int | (> x 0)})) : int (let ((g (lambda ((y : int)) (/ 10 y)))) (g (- x 1))))") [ "refine/precondition" ];
    strs
      (codes "(fn f ((x : {x : int | (> x 0)})) : (list int) (let ((g (lambda ((y : int)) (/ 10 y)))) (List.map g [ x ])))")
      [ "refine/precondition" ];
    (* the result κ of a direct call *)
    strs (codes "(fn f ((x : {x : int | (> x 0)})) : int (let ((g (lambda ((y : int)) y))) (/ 10 (g x))))") []);
  reg "liquid: a polymorphic call's result keeps the arguments' refinement" (fun () ->
    let pick = "(fn pick ((a : t) (b : t)) : t a)\n" in
    strs (codes (pick ^ "(fn f ((x : {x : int | (> x 0)})) : int (/ 10 (pick x 5)))")) [];
    strs (codes (pick ^ "(fn f ((x : {x : int | (> x 0)})) : int (/ 10 (pick x 0)))")) [ "refine/precondition" ]);
  reg "liquid: letrec refinements are never inferred (06 §4.1)" (fun () ->
    let ks, _, _ =
      solve "(fn f ((x : {x : int | (> x 0)})) : int (letrec ((g ((l : (list int))) (match l ([] 0) ((:: _ t) (g t))))) (g [ x ])))"
    in
    (* the only κ is the match join inside g; none refines its parameter *)
    strs (List.filter_map (fun (k, b, _) -> if b = "l" then Some k else None) ks) [];
    Run.eq (List.length ks) 1);
  reg "fixes: the 06 §10 stats.nl example ranks strengthen_precondition first, no raise_budget" (fun () ->
    let d = one ~file:"stats.nl" (fixture "stats") in
    strs (kinds d) [ "strengthen_precondition"; "guard_and_return_result"; "add_measure" ];
    let f = List.hd d.fixes in
    Run.eq f.title "require a non-empty list";
    Run.eq f.applicability Diag.Maybe;
    Run.eq f.cls Diag.Local;
    (match f.edits with
    | [ Replace { replace; path; _ } ] ->
        Run.eq replace "{l : (list int) | (> (len l) 0)}";
        Run.eq path [ 2; 2; 0; 2 ]
    | _ -> failwith "one replace edit expected");
    (match (List.nth d.fixes 1).edits with
    | [ Replace { replace; path; _ } ] ->
        Run.eq replace "(if (= n 0) (Error Empty) (Ok (/ s n)))";
        Run.eq path [ 2; 5; 2 ]
    | _ -> failwith "one replace edit expected");
    Run.eq (List.nth d.fixes 1).title "return Error on the empty list";
    let j = Yojson.Safe.to_string (Diag.to_json d) in
    Run.contains j {|{"kind":"strengthen_precondition","title":"require a non-empty list","applicability":"maybe","class":"local","edits":|});
  reg "fixes: refine/timeout has raise_budget last" (fun () ->
    let d =
      one "(fn f ((x : int) (y : int)) : int (budget 1) (if (and (> x 3) (< y (* 2 x)) (> (+ x y) 7)) (/ x (- y (* 2 x))) 0))"
    in
    Run.eq d.code "refine/timeout";
    strs (kinds d) [ "add_assert_step"; "raise_budget" ];
    Run.eq (List.nth d.fixes 1).title "raise the budget: (budget 2)");
  reg "fixes: postcondition and match_to_unfold hints" (fun () ->
    let d =
      one
        "(measure size ((l : (list int))) : int (match l ([] 0) ((:: _ t) (+ 1 (size t)))))\n\
         (fn f ((l : (list int))) : {r : int | (> r 0)} (size l))"
    in
    strs (kinds d) [ "weaken_postcondition"; "add_assert_step"; "match_to_unfold"; "add_measure" ];
    Run.eq (List.nth d.fixes 2).title "match on l so that size unfolds");
  reg "readability: intermediate values are shown as what they stand for" (fun () ->
    Run.eq (messages "(fn f ((xs : (list int))) : int (/ 10 (List.length xs)))")
      [ "cannot show (<> (len xs) 0) for the divisor of /; fails for (len xs)=0" ];
    Run.eq (messages "(fn f ((l : (list int))) : {v : (list int) | (> (len v) 1)} (:: 1 l))")
      [ "cannot show (> (len (:: 1 l)) 1) for the result of `f`; fails for (len l)=0" ])

let init () =
  init ();
  reg "liquid: an inferred refinement is shown in actual and env (source inferred), never as a κ" (fun () ->
    let d = one "(fn f ((o : (option int))) : int (let ((k (match o ((Some _) 0) (None 1)))) (/ 10 k)))" in
    Run.eq d.message "cannot show (<> k 0) for the divisor of /; fails for k=0";
    Run.eq d.actual (Some "{k : int | (and (>= k 0) (<= k 1))}");
    strs (List.map (fun (n, _, _, r, s) -> n ^ " " ^ Option.get r ^ " " ^ Option.get s) d.env)
      [ "o true declared"; "k (and (>= k 0) (<= k 1)) inferred" ])
