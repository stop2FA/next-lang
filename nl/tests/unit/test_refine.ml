(* The refinement checker end to end (M5; spec 06 §9, §10, §13): the 06 §13 Examples 1, 2, 3
   and 7 prove; each with one fact removed fails with its code and a counterexample;
   the 06 §10 stats.nl diagnostic. Needs z3; skipped when it is not on PATH. *)
open Nl

let z3_available () = Sys.command "command -v z3 >/dev/null 2>&1" = 0

let with_cache f =
  let dir = Testlib.temp_file "nlrefine" "" in
  Sys.remove dir;
  Sys.mkdir dir 0o755;
  let old = Sys.getenv_opt "XDG_CACHE_HOME" in
  Unix.putenv "XDG_CACHE_HOME" dir;
  Fun.protect f ~finally:(fun () -> Unix.putenv "XDG_CACHE_HOME" (Option.value old ~default:""))

(* Every test of this file needs z3 and a private cache. *)
let reg name f =
  Run.register name (fun () -> if not (z3_available ()) then print_endline "  (skipped: z3 not on PATH)" else with_cache f)

let fixture n = Run.read ("nl/tests/unit/refine/" ^ n ^ ".nl")
let strs = Run.eq ~show:(fun l -> "[" ^ String.concat "; " l ^ "]")
let codes ?file src = Testlib.refine_codes ?file src
let messages src = List.map (fun (d : Diag.t) -> d.message) (Testlib.refine_diags src)

let field k (j : Yojson.Safe.t) = match j with `Assoc l -> ( match List.assoc_opt k l with Some v -> v | None -> `Null) | _ -> `Null

let one ?file src =
  match Testlib.refine_diags ?file src with
  | [ d ] -> d
  | ds -> failwith (Printf.sprintf "expected one diagnostic, got [%s]" (String.concat "; " (List.map (fun (d : Diag.t) -> d.code ^ ": " ^ d.message) ds)))

let has_counterexample (d : Diag.t) =
  match d.counterexample with
  | Some (`Assoc l) when List.mem_assoc "model" l && List.mem_assoc "may_be_spurious" l -> ()
  | _ -> failwith ("no counterexample on " ^ d.code)

let init () =
  reg "refine: Examples 1, 2, 3 and 7 of 06 §13 prove with zero diagnostics" (fun () ->
    List.iter (fun n -> strs (codes ~file:(n ^ ".nl") (fixture n)) []) [ "ex1"; "ex2"; "ex3"; "ex7" ]);
  reg "refine: Example 1 without (<= 0 i) fails refine/precondition at Array.get!" (fun () ->
    let d = one (fixture "ex1-no-lower") in
    Run.eq d.code "refine/precondition";
    Run.eq d.message "cannot show (and (<= 0 i) (< i (alen v))) for argument 2 of Array.get!; fails for i=-1, (alen v)=0";
    has_counterexample d);
  reg "refine: Example 2 with (list int) is the 06 §10 stats.nl diagnostic" (fun () ->
    let d = one ~file:"stats.nl" (fixture "stats") in
    Run.eq d.code "refine/precondition";
    Run.eq d.message "cannot show (<> n 0) for the divisor of /; fails for (len xs)=0";
    Run.eq d.expected (Some "{d : int | (<> d 0)}");
    Run.eq d.actual (Some "{n : int | (= n (len xs))}");
    let ob = Option.get d.obligation and cx = Option.get d.counterexample in
    Run.eq (Yojson.Safe.to_string ob)
      {|{"origin":"precondition of argument 2 of /","hypotheses":["(>= (len xs) 0)","(= n (len xs))"],"goal":"(<> n 0)","solver":"z3","verdict":"sat-negation","rlimit":5000000,"wrap_only":false}|};
    Run.eq (field "may_be_spurious" cx) (`Bool false);
    Run.eq (field "(len xs)" (field "model" cx)) (`Int 0);
    Run.eq (field "n" (field "model" cx)) (`Int 0);
    strs (List.map (fun (n, _, _, r, s) -> n ^ " " ^ Option.get r ^ " " ^ Option.get s) d.env)
      [ "xs true declared"; "s (if (in_range (sum-of xs)) (= s (sum-of xs)) true) inferred"; "n (= n (len xs)) callee: List.length" ];
    let j = Diag.to_json d in
    Run.eq (field "refinement" (List.hd (Yojson.Safe.Util.to_list (field "env" j)))) (`String "true");
    Run.eq (field "see" (field "related" j)) (`List [ `String "refine/violated"; `String "refine/postcondition" ]));
  reg "refine: Example 3 with (list a) fails refine/unreachable" (fun () ->
    let d = one (fixture "ex3-list") in
    Run.eq d.code "refine/unreachable";
    Run.eq d.message "cannot show false for the unreachable arm";
    has_counterexample d);
  reg "refine: Example 7 without the insufficient-funds guard fails refine/violated on the new balance" (fun () ->
    let d = one (fixture "ex7-no-guard") in
    Run.eq d.code "refine/violated";
    Run.contains d.message "for field `bal` of account; fails for amt=";
    has_counterexample d);
  reg "refine: (+ i 1) under (< i (alen a)) may overflow the bound; Example 1-style bounds pass" (fun () ->
    strs
      (codes "(fn f ((i : {i : int | (< i (alen a))}) (a : (array int))) : int (Array.get! a (+ i 1)))")
      [ "refine/precondition" ];
    strs
      (codes "(fn f ((a : (array int)) (i : {i : int | (and (<= 0 i) (< (+ i 1) (alen a)))})) : int (Array.get! a (+ i 1)))")
      [];
    strs (codes "(fn f ((a : (array int)) (i : {i : int | (and (<= 0 i) (< i (alen a)))})) : int (Array.get! a i))") []);
  reg "refine: short-circuit and/or guard the divisor" (fun () ->
    strs (codes "(fn f ((x : int) (y : int)) : bool (and (<> y 0) (> (/ x y) 1)))") [];
    strs (codes "(fn f ((x : int) (y : int)) : bool (or (= y 0) (> (/ x y) 1)))") [];
    strs (codes "(fn f ((x : int) (y : int)) : bool (or (<> y 0) (> (/ x y) 1)))") [ "refine/precondition" ];
    strs (codes "(fn f ((x : int) (y : int)) : bool (> (/ x y) 1))") [ "refine/precondition" ]);
  reg "refine: postconditions, ensures, asserts, decreases" (fun () ->
    strs (codes "(fn f ((x : int)) : {r : int | (> r x)} (requires (< x 100)) (+ x 1))") [];
    strs (codes "(fn f ((x : int)) : {r : int | (> r x)} (+ x 1))") [ "refine/postcondition" ];
    strs (codes "(fn f ((x : int)) : int (ensures (>= result 0)) (if (< x 0) (neg x) x))") [ "refine/postcondition" ];
    strs (codes "(fn f ((x : int)) : int (requires (> x -5)) (ensures (>= result 0)) (if (< x 0) (neg x) x))") [];
    Run.eq (messages "(fn f ((x : int)) : int (do (assert (> x 0)) x))") [ "cannot show (> x 0) for the assert; fails for x=0" ];
    strs (codes "(fn f ((x : int)) : int (if (> x 0) (do (assert (> x 0)) x) 0))") [];
    strs
      (codes "(fn f ((n : int)) : int (requires (>= n 0)) (decreases n) (if (= n 0) 0 (f (- n 1))))")
      [];
    (* without the requires: negative inputs reach the call, and (- n 1) wraps at min_int so the call need not decrease *)
    Run.eq
      (messages "(fn f ((n : int)) : int (decreases n) (if (= n 0) 0 (f (- n 1))))")
      [ "cannot show (<= 0 (- n 1)) for the decreases measure at the call to `f`; fails for n=-4611686018427387904";
        "cannot show (< (- n 1) n) for the decreases measure at the call to `f`; fails for n=-4611686018427387904" ];
    strs (codes "(fn f ((n : int)) : int (requires (>= n 0)) (decreases n) (if (= n 0) 0 (f n)))") [ "refine/decreases" ]);
  reg "refine: decreases at the call site" (fun () ->
    (* 04 §2 rule 2, 06 §6: (<= 0 e') and (< e' e) at every recursive call, nothing on entry *)
    strs (codes "(fn fuel ((n : int)) : int (decreases n) (if (<= n 0) 0 (+ 1 (fuel (- n 1)))))") [];
    strs (codes "(fn f ((n : int)) : int (requires (>= n 0)) (decreases n) (if (= n 0) 0 (f (- n 1))))") [];
    strs (codes ~file:"refine-1.nl" (Run.read "examples/refine-1.nl")) [];
    strs (codes "(fn g ((n : int)) : int (decreases n) (match n (_ (when (> n 0)) (g (- n 1))) (_ 0)))") [];
    Run.eq
      (messages "(fn f ((n : int)) : int (decreases n) (f (- n 1)))")
      [ "cannot show (<= 0 (- n 1)) for the decreases measure at the call to `f`; fails for n=-4611686018427387904";
        "cannot show (< (- n 1) n) for the decreases measure at the call to `f`; fails for n=-4611686018427387904" ];
    (* without the requires, negative inputs loop *)
    Run.eq
      (messages "(fn f ((n : int)) : int (decreases n) (if (= n 0) 0 (f (- n 1))))")
      [ "cannot show (<= 0 (- n 1)) for the decreases measure at the call to `f`; fails for n=-4611686018427387904";
        "cannot show (< (- n 1) n) for the decreases measure at the call to `f`; fails for n=-4611686018427387904" ];
    (* a recursive call before its guard: the path condition is the call's own position *)
    Run.eq
      (messages "(fn g ((n : int)) : int (decreases n) (let ((r (g (- n 1)))) (if (<= n 0) 0 (+ 1 r))))")
      [ "cannot show (<= 0 (- n 1)) for the decreases measure at the call to `g`; fails for n=-4611686018427387904";
        "cannot show (< (- n 1) n) for the decreases measure at the call to `g`; fails for n=-4611686018427387904" ];
    (* a group: the mate call (b (- n 2)) is negative at n=1 *)
    Run.eq
      (messages
         "(fn a ((n : int)) : int (decreases n) (if (<= n 0) 0 (b (- n 2))))\n(fn b ((n : int)) : int (decreases n) (if (<= n 0) 0 (a (- n 1))))")
      [ "cannot show (<= 0 (- n 2)) for the decreases measure at the call to `b`; fails for n=1" ];
    (* the non-negativity diagnostic's fixes are exactly the one hint, with no edit *)
    match Testlib.refine_diags "(fn f ((n : int)) : int (decreases n) (if (= n 0) 0 (f (- n 1))))" with
    | d :: _ ->
        Run.eq
          (List.map (fun (f : Diag.fix) -> (f.title, f.kind, f.applicability = Diag.Hint, f.edits = [])) d.fixes)
          [ ("guard the recursive call with a base case, or add a (requires …) under which the measure stays non-negative on this path",
             Some "guard_and_return_result", true, true) ]
    | [] -> failwith "expected a diagnostic");
  reg "refine: higher-order: refined arrow parameters, lambdas and function values" (fun () ->
    let app = "(fn app ((f : (-> (x : {x : int | (> x 0)}) int)) (y : int)) : int (f y))" in
    strs (codes app) [ "refine/precondition" ];
    strs (codes "(fn app ((f : (-> (x : {x : int | (> x 0)}) int)) (y : int)) : int (f 1))") [];
    let twice = "(fn twice ((f : (-> (x : int) {r : int | (> r 0)}))) : {r : int | (> r 0)} (f 1))\n" in
    strs (codes twice) [];
    strs (codes (twice ^ "(fn g ((u : int)) : int (twice (lambda ((x : int)) (- 0 x))))")) [ "refine/precondition" ];
    strs (codes (twice ^ "(fn g ((u : int)) : int (twice (lambda ((x : int)) 5)))")) [];
    let h = "(fn h ((x : {x : int | (> x 0)})) : {r : int | (> r 0)} x)\n" in
    strs (codes (h ^ twice ^ "(fn g ((u : int)) : int (twice h))")) [ "refine/precondition" ];
    strs (codes (h ^ "(fn g ((l : (list int))) : (list int) (List.map h l))")) [ "refine/precondition" ]);
  reg "refine: let? payloads and wildcard arms keep what is known" (fun () ->
    strs
      (codes
         "(fn g ((x : int)) : (result int (| Bad)) (Ok x))\n(fn f ((u : int)) : (result int (| Bad)) (let? ((y (g u))) (if (= y 0) (Ok 0) (Ok (/ 10 y)))))")
      [];
    strs (codes "(fn f ((l : (list int))) : int (match l ([] 0) (_ (/ 10 (List.length l)))))") [];
    strs (codes "(type t (| A (B int) C))\n(fn f ((x : t) (y : int)) : int (match x (A 0) ((B _) 1) (_ (match x (A (unreachable)) ((B _) (unreachable)) (C y)))))") []);
  reg "refine: uninterpreted mul makes the counterexample possibly spurious" (fun () ->
    let d = one "(fn f ((x : int) (y : int)) : int (/ 1 (* x y)))" in
    Run.eq (field "may_be_spurious" (Option.get d.counterexample)) (`Bool true);
    let d = one "(fn f ((x : int) (y : int)) : int (/ 1 (* 2 y)))" in
    Run.eq (field "may_be_spurious" (Option.get d.counterexample)) (`Bool false));
  reg "refine: an exhausted budget is refine/timeout, with the message shape" (fun () ->
    let src =
      "(fn f ((x : int) (y : int)) : int (budget 1) (if (and (> x 3) (< y (* 2 x)) (> (+ x y) 7)) (/ x (- y (* 2 x))) 0))"
    in
    let d = one src in
    Run.eq d.code "refine/timeout";
    Run.eq d.message "the solver exhausted its budget (rlimit 1) on precondition of argument 2 of /";
    Run.eq (field "verdict" (Option.get d.obligation)) (`String "unknown");
    Run.eq (field "rlimit" (Option.get d.obligation)) (`Int 1);
    Run.eq d.counterexample None);
  Run.register "refine: unknown is refine/unproven, with the message shape (no solver needed)" (fun () ->
    let o : Vc.obligation =
      { origin = "assert"; span = Loc.dummy; path = [ 0 ]; hyps = []; goal = Logic.True; code = "refine/violated";
        env_excerpt = []; decls = []; expected = None; actual = None; abinder = None; budget = None; defs = []; srcs = []; names = []; site = (Loc.dummy, [ 0 ]); cfacts = [] }
    in
    let d = Option.get (Refine.diagnostic o (Solver.Unknown "incomplete") ~rlimit:5) in
    Run.eq d.code "refine/unproven";
    Run.eq d.message "the solver returned unknown (incomplete) on assert";
    Run.eq (Refine.diagnostic o Solver.Unsat ~rlimit:5) None);
  reg "refine: no z3 process outlives a check" (fun () ->
    ignore (codes (fixture "ex1"));
    Run.eq (Sys.command (Printf.sprintf "pgrep -P %d -x z3 >/dev/null" (Unix.getpid ()))) 1);
  Run.register "refine: with refine off (the default) nothing changes" (fun () ->
    Run.eq (List.filter (fun (d : Diag.t) -> Diag.phase d = "refine") (Testlib.diags_all (fixture "stats"))) [])

(* Soundness fixtures: each program under refine/soundness must fail (the fail-* files) or prove (the prove-*
   files), with pinned codes. *)
let soundness n = Run.read ("nl/tests/unit/refine/soundness/" ^ n ^ ".nl")

let init_soundness () =
  reg "refine soundness: the refine/soundness programs fail or prove with the pinned codes" (fun () ->
    List.iter
      (fun (n, want) -> Run.eq ~show:(fun l -> n ^ ": [" ^ String.concat "; " l ^ "]") (codes (soundness n)) want)
      [ ("fail-clobber-then-deref", [ "refine/precondition" ]); ("fail-int-cell-as-nat", [ "refine/postcondition" ]);
        ("fail-nat-cell-to-int-writer", [ "refine/precondition" ]); ("fail-shadowed-let", [ "refine/postcondition" ]);
        ("fail-shadowed-match-binder", [ "refine/postcondition" ]);
        ("fail-binder-named-like-param", [ "refine/postcondition" ]); ("fail-or-guard-division", [ "refine/precondition" ]);
        ("fail-decreases-wrong-arg", [ "refine/decreases"; "refine/decreases"; "refine/precondition" ]);
        ("fail-weak-ensures", [ "refine/postcondition" ]); ("fail-and-guard-division", [ "refine/precondition" ]);
        ("fail-record-update-item", [ "refine/postcondition"; "refine/postcondition" ]); ("prove-guarded-division", []);
        ("prove-ensures-and-decreases", []); ("prove-match-length", []) ]);
  reg "refine: cell contents are invariant: (ref nat) is not a (ref int), nor the reverse" (fun () ->
    let nat = "(type nat {v : int | (<= 0 v)})\n" in
    let d = one (soundness "fail-clobber-then-deref") in
    Run.eq d.code "refine/precondition";
    Run.contains d.message "for argument 1 of clobber";
    strs (codes (nat ^ "(fn g ((r : (ref int))) : (ref nat) r)")) [ "refine/postcondition" ];
    strs (codes (nat ^ "(fn g ((r : (ref nat))) : (ref int) r)")) [ "refine/postcondition" ];
    strs (codes (nat ^ "(fn g ((r : (ref nat))) : (ref nat) r)")) [];
    strs (codes (nat ^ "(fn g ((a : (array nat))) : (array int) a)")) [ "refine/postcondition" ];
    strs (codes (nat ^ "(type c (record (cell : (ref int))))\n(fn g ((r : (ref nat))) : c {cell r})")) [ "refine/violated" ];
    strs (codes (nat ^ "(type c (| (C (ref int))))\n(fn g ((r : (ref nat))) : c (C r))")) [ "refine/violated" ];
    strs (codes (nat ^ "(fn g ((l : (list nat))) : (list int) l)")) []);
  reg "refine: a record update does not inherit the original's refined type" (fun () ->
    let box = "(type nat {v : int | (<= 0 v)})\n(type (box a) (record (item : a) (tag : int)))\n" in
    strs (codes (box ^ "(fn bad ((p : (box nat))) : (box nat) {p with item -1})")) [ "refine/postcondition" ];
    strs (codes (box ^ "(fn bad2 ((p : (box int))) : (box nat) p)")) [ "refine/postcondition" ];
    strs (codes (box ^ "(fn good ((p : (box nat))) : (box nat) {p with item 1})")) [];
    strs (codes (box ^ "(fn good2 ((p : (box nat))) : (box nat) {p with tag -1})")) []);
  reg "refine: = on a type containing a float gives no equality hypothesis" (fun () ->
    let pt = "(type pt (record (x : float) (n : int)))\n" in
    strs (codes (pt ^ "(fn f ((a : pt) (b : pt) (y : int)) : int (if (= a b) (if (= (. a n) 0) 0 (/ y (. b n))) 0))")) [ "refine/precondition" ];
    strs (codes (pt ^ "(fn f ((a : pt) (b : pt) (y : int)) : int (if (= (. a n) (. b n)) (if (= (. a n) 0) 0 (/ y (. b n))) 0))")) [];
    strs (codes (pt ^ "(fn f ((a : pt) (y : int)) : int (let ((b a)) (if (= (. b n) 0) 0 (/ y (. a n)))))")) [ "refine/precondition" ]);
  reg "refine: deep subtyping consults the Variance table" (fun () ->
    let nat = "(type nat {v : int | (<= 0 v)})\n" in
    let mbox = nat ^ "(type (mbox a) (record (mutable v : a)))\n" in
    strs (codes (mbox ^ "(fn f ((b : (mbox nat))) : (mbox int) b)")) [ "refine/postcondition" ];
    strs (codes (mbox ^ "(fn f ((b : (mbox int))) : (mbox nat) b)")) [ "refine/postcondition" ];
    let pair = nat ^ "(type (pair a) (| (Pair a a)))\n" in
    strs (codes (pair ^ "(fn f ((b : (pair nat))) : (pair int) b)")) [];
    strs (codes (pair ^ "(fn f ((b : (pair int))) : (pair nat) b)")) [ "refine/postcondition" ]);
  reg "refine: a non-bool condition value never makes a branch assume false" (fun () ->
    strs (codes "(fn f ((x : int) (y : int)) : int (if (Bool.not (= y 0)) (/ x y) (/ x y)))") [ "refine/precondition"; "refine/precondition" ])

(* the refined prelude signatures come from the .nli files. *)
let init_nli () =
  reg "refine nli: Examples 1, 3 and 5 prove through the .nli refinements" (fun () ->
    List.iter (fun n -> strs (codes ~file:(n ^ ".nl") (fixture n)) []) [ "ex1"; "ex3"; "ex5" ]);
  reg "refine nli: Char.code's result refinement proves (< (Char.code c) 256)" (fun () ->
    strs (codes "(fn f ((c : char)) : int (let ((n (Char.code c))) (do (assert (< n 256)) n)))") [];
    strs (codes "(fn f ((c : char)) : int (let ((n (Char.code c))) (do (assert (< n 255)) n)))") [ "refine/violated" ]);
  reg "refine nli: nl type --node shows the refinement of a written param and of an inferred let-local" (fun () ->
    let at src path = Tools.node_refinement ~file:"t.nl" src path in
    Run.eq (at "(fn f ((i : {j : int | (> j 0)})) : int i)" [ 0; 5 ]) (Some "{i : int | (> i 0)}");
    Run.eq (at "(fn f ((i : int)) : int i)" [ 0; 5 ]) None;
    Run.eq (at "(fn f ((l : (list int))) : int (let ((n (List.length l))) n))" [ 0; 5; 2 ]) (Some "{n : int | (= n (len l))}");
    match at "(fn f ((o : (option int))) : int (let ((k (match o ((Some v) 1) (None 2)))) k))" [ 0; 5; 2 ] with
    | Some r -> Run.contains r "(> k 0)"
    | None -> failwith "no inferred refinement for k")

(* no [%k] in what nl type and fixes print; .nli predicates checked at import. *)
let init_nli_terms () =
  reg "refine nli: an intermediate value is shown as its defining term in nl type and in fixes" (fun () ->
    Run.eq
      (Tools.node_refinement ~file:"t.nl" "(fn f ((x : int)) : int\n  (let ((k (if (> x 0) x (- 0 x))))\n    (do (assert (>= k 0)) k)))" [ 0; 5; 2; 2 ])
      (Some "{k : int | (= k (if (> x 0) x (- 0 x)))}");
    let d = one "(fn f ((l : (list int))) : int (Array.get! (Array.of_list l) (List.length l)))" in
    strs
      (List.map (fun (x : Diag.fix) -> x.title) d.fixes)
      [ "return Error unless (and (<= 0 (len l)) (< (len l) (alen (Array.of_list l))))";
        "only if the needed fact is not expressible with existing measures" ]);
  reg "refine nli: a malformed predicate of an unused imported .nli val is refine/bad-pred at the .nli" (fun () ->
    let dir = Testlib.temp_dir "nlbadnli" "" in
    Out_channel.with_open_bin (Filename.concat dir "b.nli") (fun oc ->
        output_string oc "(val bad : (-> (n : {n : int | (> myfn 0)}) int))\n(val ok : (-> (n : {n : int | (> n 0)}) int))\n");
    let file = Filename.concat dir "t.nl" in
    let ds = Testlib.refine_diags ~file "(import B (ocaml \"b.nli\"))\n(fn f () : int 1)\n" in
    strs (List.map (fun (d : Diag.t) -> Printf.sprintf "%s %s:%d:%d %s" d.code (Filename.basename d.primary.span.file) d.primary.span.start.line d.primary.span.start.col d.message) ds)
      [ "refine/bad-pred b.nli:1:35 unbound binder `myfn`" ];
    (* a use reports it once *)
    strs (List.map Diag.code (Testlib.refine_diags ~file "(import B (ocaml \"b.nli\"))\n(fn f () : int (B.bad 1))\n")) [ "refine/bad-pred" ])

(* Parallel branches, tuple patterns and nullary constructors under the refinement checker. *)
let init () =
  init ();
  reg "refine: a parallel branch sees the outer binding, not an earlier branch's name" (fun () ->
    let f want = "(fn f ((pool : Par.pool) (a : int)) : int (requires (= a 0)) (parallel pool (a 1) (b a) (do (assert (= b " ^ want ^ ")) b)))\n" in
    strs (codes (f "1")) [ "refine/violated" ];
    strs (codes (f "0")) []);
  reg "refine: a tuple pattern binds each component with its written refinement" (fun () ->
    let split r = "(fn split ((l : (list int))) : (tuple int " ^ r ^ ") (tuple 0 l))\n" in
    let use = "(fn f ((l : (list int))) : {r : (list int) | (<= (len r) (len l))} (match (split l) ((tuple _ b) b)))\n" in
    strs (codes (split "{b : (list int) | (<= (len b) (len l))}" ^ use)) [];
    strs (codes (split "(list int)" ^ use)) [ "refine/postcondition" ]);
  reg "refine: a pattern on a tuple literal binds the components themselves" (fun () ->
    let f idx =
      "(fn f ((a : (array int)) (i : int)) : unit\n\
      \  (match (tuple (Array.get? a " ^ idx ^ ") 0) ((tuple (Some _) _) (Array.set! a i 1)) (_ ())))\n"
    in
    strs (codes (f "i")) [];
    strs (codes (f "0")) [ "refine/precondition" ]);
  reg "refine: a nullary constructor holds nothing to check against its parameters' refinements" (fun () ->
    strs (codes "(fn f () : (option {v : int | (> v 0)}) None)\n") [];
    strs (codes "(fn f () : (list {v : int | (> v 0)}) [])\n") [];
    strs (codes "(fn f () : (option {v : int | (> v 0)}) (Some 0))\n") [ "refine/postcondition" ])

(* the Par.for index refinement (07 §6) discharges Iarray.get! inside the body. *)
let e2 =
  "(fn count-evens ((pool : Par.pool) (xs : (iarray int))) : int\n\
  \  (let ((c (Atomic.make 0)))\n\
  \    (do\n\
  \      (Par.for pool 0 (Iarray.length xs)\n\
  \        (lambda (i) (when (= (mod (Iarray.get! xs i) 2) 0) (Atomic.incr c))))\n\
  \      (Atomic.get c))))\n"

let init_par () =
  reg "refine: count-evens proves" (fun () ->
    let all = List.map (fun (d : Diag.t) -> d.code ^ ": " ^ d.message) (snd (Driver.check_source ~refine:true ~file:"e2.nl" e2)) in
    strs all []);
  reg "refine: a Par.for range one past the end fails" (fun () ->
    let src =
      "(fn f ((pool : Par.pool) (xs : (iarray int))) : unit\n\
      \  (Par.for pool 0 (+ (Iarray.length xs) 1) (lambda (i) (when (= (Iarray.get! xs i) 0) ()))))\n"
    in
    strs (List.map Diag.code (snd (Driver.check_source ~refine:true ~file:"t.nl" src))) [ "refine/precondition" ]);
  Run.register "trust: Par.for and Par.with_pool count as refined .nli items" (fun () ->
    let src =
      "(fn main ((env : Eio.env)) : unit\n\
      \  (Par.with_pool env 2 (lambda ((pool : Par.pool)) (Par.for pool 0 3 (lambda (i) ())))))\n"
    in
    let a = Driver.analyse ~file:"t.nl" src in
    strs (List.map (fun (n, _, _) -> n) (Trust.nli_uses (Option.get a.tast))) [ "Par.with_pool"; "Par.for" ];
    Run.eq a.trust.nli_refined 2)

let init_par2 () =
  reg "refine: Iarray.length is alen in the logic" (fun () ->
    let f r = "(fn f ((xs : (iarray int))) : {n : int | " ^ r ^ "} (Iarray.length xs))\n" in
    strs (codes (f "(= n (Iarray.length xs))")) [];
    strs (codes (f "(< n (Iarray.length xs))")) [ "refine/postcondition" ];
    strs (codes "(fn g ((xs : (iarray int)) (i : int)) : int (requires (and (<= 0 i) (< i (Iarray.length xs)))) (Iarray.get! xs i))\n") [])

(* the lambda's parameter is shown by its name; a measure arm may call Iarray.length. *)
let init_sorts_wrap () =
  reg "refine: a Par.for lambda's parameter is shown by its own name, and the fix parses" (fun () ->
    let d =
      one
        "(fn f ((pool : Par.pool) (xs : (iarray int))) : unit\n\
        \  (Par.for pool 0 (+ (Iarray.length xs) 1) (lambda (i) (when (= (Iarray.get! xs i) 0) ()))))\n"
    in
    Run.eq d.code "refine/precondition";
    Run.eq d.message "cannot show (and (<= 0 i) (< i (alen xs))) for argument 2 of Iarray.get!; fails for (alen xs)=0";
    let reps = List.concat_map (fun (x : Diag.fix) -> List.filter_map (function Diag.Replace { replace; _ } -> Some replace | _ -> None) x.edits) d.fixes in
    if reps = [] then failwith "no replacement edit";
    List.iter
      (fun r ->
        let rd = Reader.read_string ~file:"fix.nl" r in
        Run.eq (List.length rd.tops, List.map Diag.code rd.diags) (1, []);
        Run.eq (String.length r > 0 && not (String.contains r '%')) true;
        Run.contains r "(< i (alen xs))")
      reps);
  reg "refine: a measure arm may call Iarray.length (alen)" (fun () ->
    let src k =
      "(type r (record (a : (iarray int))))\n\
       (measure m ((x : r)) : int (match x ({a} (Iarray.length a))))\n\
       (fn f ((x : r)) : {n : int | (= n " ^ k ^ ")} (Iarray.length (. x a)))\n"
    in
    strs (codes (src "(m x)")) [];
    strs (codes (src "(+ 1 (m x))")) [ "refine/postcondition" ]);
  (* refinements over GADT programs. *)
  let expr =
    "(type (expr a) (gadt (Int ((n : int)) (expr int)) (Bool ((b : bool)) (expr bool)) (If ((c : (expr bool)) (t : (expr a)) (e : (expr a))) (expr a)) (Add ((l : (expr int)) (r : (expr int))) (expr int)) (Eq ((l : (expr int)) (r : (expr int))) (expr bool))))\n"
  in
  let eval =
    "(fn eval ((e : (expr a))) : a (match e ((Int n) n) ((Bool b) b) ((If c t f) (if (eval c) (eval t) (eval f))) ((Add l r) (+ (eval l) (eval r))) ((Eq l r) (= (eval l) (eval r)))))\n"
  in
  let size =
    "(fn size ((e : (expr a))) : int (match e ((Int _) 1) ((Bool _) 1) ((If c t f) (+ (size c) (+ (size t) (size f)))) ((Add l r) (+ (size l) (size r))) ((Eq l r) (+ (size l) (size r)))))\n"
  in
  let default =
    "(fn default ((e : (expr a))) : a (match e ((Int _) 0) ((Bool _) false) ((If _ t _) (default t)) ((Add _ _) 0) ((Eq _ _) true)))\n"
  in
  let all_codes src =
    List.map (fun (d : Diag.t) -> d.code ^ ": " ^ d.message)
      (List.filter (fun (d : Diag.t) -> not (List.mem d.code Testlib.gate_codes)) (snd (Driver.check_source ~refine:true ~file:"test.nl" src)))
  in
  reg "refine: gadt eval has no obligations that fail" (fun () -> strs (all_codes (expr ^ eval ^ size ^ default)) []);
  reg "refine: a refined closed constructor argument is an obligation" (fun () ->
    let lit = "(type (e a) (gadt (Lit ((n : {n : int | (>= n 0)})) (e int))))\n" in
    strs (codes (lit ^ "(val bad : (e int) (Lit -1))")) [ "refine/violated" ];
    strs (codes (lit ^ "(val good : (e int) (Lit 3))")) [];
    strs (codes (lit ^ "(fn pos ((x : (e int))) : {r : int | (>= r 0)} (match x ((Lit n) n)))")) [];
    strs (codes (lit ^ "(fn pos ((x : (e int))) : {r : int | (>= r 1)} (match x ((Lit n) n)))")) [ "refine/postcondition" ]);
  reg "refine: a refined argument over a type variable is unsupported" (fun () ->
    let d = one "(type (ne a) (gadt (One ((xs : {v : (list a) | (> (len v) 0)})) (ne a))))" in
    Run.eq d.code "refine/unsupported";
    Run.eq d.message "refined argument `xs` of GADT constructor `One` mentions a type variable; v0 refines closed argument types only";
    strs (codes "(type (ne a) (gadt (One ((xs : (list a)) (k : {k : int | (> k 0)})) (ne a))))") []);
  reg "refine: measures over GADT types are rejected" (fun () ->
    let d = one (expr ^ "(measure m ((e : (expr int))) : int (match e ((Int n) n) ((Add l r) 0) ((If c t f) 0)))") in
    Run.eq d.code "refine/bad-measure";
    Run.eq d.message "measures over GADT types are not supported in v0");
  reg "refine: cross-sort arms forget" (fun () ->
    let fmt =
      "(type (fmt a) (gadt (Lit ((s : string) (k : (fmt a))) (fmt a)) (IntF ((k : (fmt a))) (fmt (-> int a))) (End () (fmt string))))\n"
    in
    strs
      (all_codes
         (fmt
        ^ "(fn go ((f : (fmt a)) (acc : string)) : a (match f ((IntF k) (lambda (n) (go k (^ acc (Int.to_string n))))) ((Lit s k) (go k (^ acc s))) (End acc)))"))
      []);
  reg "refine: a spec is instantiated at its own sort (an abstract-typed value against an int spec)" (fun () ->
    let ex = "(type (expr a) (gadt (Int ((n : int)) (expr int)) (Bool ((b : bool)) (expr bool))))\n" in
    (* the divisor and the result spec are int; [y : a] is a fresh int there, known to be nothing *)
    strs (all_codes (ex ^ "(fn f ((e : (expr a)) (y : a)) : int (match e ((Int n) (/ 10 y)) (_ 1)))")) [ "refine/precondition: cannot show (<> _ 0) for the divisor of /" ];
    (* the guard's fact is about [y] at sort a, so it does not reach the fresh int *)
    strs
      (List.map (fun c -> String.sub c 0 (String.index c ':')) (all_codes (ex ^ "(fn f ((e : (expr a)) (y : a)) : int (match e ((Int n) (if (= y 0) 1 (/ 10 y))) (_ 1)))")))
      [ "refine/precondition" ];
    strs
      (List.map (fun c -> String.sub c 0 (String.index c ':'))
         (all_codes (ex ^ "(fn f ((e : (expr a)) (y : a)) : {r : int | (>= r 0)} (match e ((Int n) (if (> y 0) y 0)) (_ 0)))")))
      [ "refine/postcondition" ]);
  reg "refine: alias specs, annotations and asserts instantiate at the spec's sort" (fun () ->
    let ex = "(type nat {n : int | (>= n 0)})\n(type (expr a) (gadt (Int ((n : int)) (expr int)) (Bool ((b : bool)) (expr bool))))\n" in
    let code_of c = String.sub c 0 (String.index c ':') in
    let clean l = List.iter (fun c -> if (let has sub = let n = String.length c and k = String.length sub in let rec go i = i + k <= n && (String.sub c i k = sub || go (i + 1)) in go 0 in has "z3 error" || has "bad-pred") then failwith c) l; List.map code_of l in
    (* an alias parameter spec *)
    strs (clean (all_codes (ex ^ "(fn need ((k : nat)) : int k)\n(fn g ((e : (expr a)) (y : a)) : int (match e ((Int n) (need y)) (_ 0)))"))) [ "refine/precondition" ];
    (* a refined annotation *)
    strs (clean (all_codes (ex ^ "(fn h ((e : (expr a)) (y : a)) : int (match e ((Int n) (: y {k : int | (>= k 0)})) (_ 0)))"))) [ "refine/violated" ];
    (* an alias annotation whose checked facts reach the call *)
    strs (clean (all_codes (ex ^ "(fn need ((k : nat)) : int k)\n(fn h ((e : (expr a)) (y : a)) : int (match e ((Int n) (need (: y nat))) (_ 0)))"))) [ "refine/violated" ];
    (* an assert over the abstract-typed value *)
    strs (clean (all_codes (ex ^ "(fn h ((e : (expr a)) (y : a)) : int (match e ((Int n) (do (assert (> y 0)) 1)) (_ 0)))"))) [ "refine/violated" ]);
  reg "refine: a spec written at the locally abstract type takes its sort" (fun () ->
    let ex = "(type (expr a) (gadt (Int ((n : int)) (expr int)) (Bool ((b : bool)) (expr bool))))\n" in
    let check src want =
      let l = all_codes (ex ^ src) in
      List.iter (fun c -> if (let has sub = let n = String.length c and k = String.length sub in let rec go i = i + k <= n && (String.sub c i k = sub || go (i + 1)) in go 0 in has "z3 error" || has "bad-pred") then failwith c) l;
      strs (List.map (fun c -> String.sub c 0 (String.index c ':')) l) want
    in
    (* an ensures over [result : a] against an int arm value *)
    check "(fn e3 ((e : (expr a)) (y : a)) : a (ensures (= result y)) (match e ((Int n) n) (_ y)))" [ "refine/postcondition" ];
    check "(fn e7 ((e : (expr a)) (y : a)) : a (ensures (= result y)) (match e ((Int n) (+ y 0)) (_ y)))" [ "refine/postcondition" ];
    (* a result refinement over [a] *)
    check "(fn e8 ((e : (expr a)) (y : a)) : {r : a | (= r y)} (match e ((Int n) (+ y 0)) (_ y)))" [ "refine/postcondition" ];
    (* the same contract with a value at [a]'s own sort proves *)
    check "(fn ok ((e : (expr a)) (y : a)) : a (ensures (= result y)) (match e ((Int n) y) (_ y)))" []);
  reg "refine: a spec's sort is its program type with the abstracts substituted (compound types)" (fun () ->
    let ex = "(type (expr a) (gadt (Int ((n : int)) (expr int)) (Bool ((b : bool)) (expr bool))))\n" in
    let check src want =
      let l = all_codes (ex ^ src) in
      List.iter (fun c -> if (let has sub = let n = String.length c and k = String.length sub in let rec go i = i + k <= n && (String.sub c i k = sub || go (i + 1)) in go 0 in has "z3 error" || has "bad-pred") then failwith c) l;
      strs (List.map (fun c -> String.sub c 0 (String.index c ':')) l) want
    in
    (* a result refinement over [(list a)] against a [(list int)] arm value *)
    check "(fn keep ((e : (expr a)) (ys : (list a))) : {r : (list a) | (= r ys)} (match e ((Int n) [1 2]) (_ ys)))" [ "refine/postcondition" ];
    (* a parameter refinement over [(list a)] (the callee's [a] instantiated at the caller's constant)
       against a [(list int)] argument: a fresh list of the parameter's sort, known to be nothing *)
    check
      "(fn need ((e : (expr a)) (ys : {v : (list a) | (> (len v) 0)})) : int 0)\n\
       (fn h ((e : (expr a))) : int (match e ((Int n) (need e [1 2])) (_ 0)))"
      [ "refine/precondition" ];
    (* the same contracts at the value's own sort prove *)
    check "(fn keep ((e : (expr a)) (ys : (list a))) : {r : (list a) | (= r ys)} (match e ((Int n) ys) (_ ys)))" [];
    check
      "(fn need ((e : (expr a)) (ys : {v : (list a) | (> (len v) 0)})) : int 0)\n\
       (fn h ((e : (expr a)) (ys : {v : (list a) | (> (len v) 0)})) : int (match e ((Int n) (need e ys)) (_ 0)))"
      []);
  reg "refine: a dependent arrow argument over a constructor variable is unsupported" (fun () ->
    let d = one "(type (pp a) (gadt (P ((f : (-> (x : a) {r : int | (= r x)}))) (pp a))))\n(val v3 : (pp string) (P (lambda (x) 3)))" in
    Run.eq d.code "refine/unsupported";
    Run.eq d.message "refined argument `f` of GADT constructor `P` mentions a type variable; v0 refines closed argument types only");
  reg "refine: a value of another sort is never equated (no solver sort error)" (fun () ->
    (* the arm's [n : int] is the value of a match of type [a]; the outer pattern binds it at [a] *)
    strs
      (all_codes
         "(type (w a) (gadt (W ((n : int)) (w int))))\n\
          (fn g ((e : (w a)) (z : {z : int | (> z 0)})) : int (match (: (match e ((W n) n)) a) (r (/ 10 z))))")
      []);
  reg "refine: index facts never reach the solver" (fun () ->
    let src =
      "(type z (| Z)) (type (s n) (| (S n))) (type (vec n a) (gadt (Nil () (vec z a)) (Cons ((x : a) (xs : (vec n a))) (vec (s n) a))))\n\
       (fn head ((v : (vec (s n) a))) : {r : int | (>= r 0)} (match v ((Cons x _) 0)))\n"
    in
    let a = Driver.analyse ~file:"t.nl" src in
    let f = Option.get a.tast in
    let ctx = Vc.make ~measures:(Ast.measure_names a.core) f in
    let fn = List.find_map (function Tast.TFn fs -> List.find_opt (fun (g : Tast.fn) -> g.name = "head") fs | _ -> None) f.tops |> Option.get in
    let obs, _ = Vc.check_fn ctx fn in
    if obs = [] then failwith "expected the postcondition obligation";
    List.iter
      (fun (o : Vc.obligation) ->
        List.iter
          (fun h ->
            let s = Logic.to_string h in
            let has sub = let n = String.length s and k = String.length sub in let rec go i = i + k <= n && (String.sub s i k = sub || go (i + 1)) in go 0 in
            if has "is-Cons" || has "is-Nil" || has "Cons" then failwith ("index fact reached the solver: " ^ s))
          o.hyps)
      obs);
  (* no invariant obligation at Error; macro spans report the call site *)
  let wrap n = fixture ("wrap/" ^ n) in
  let find_sub sub s =
    let n = String.length s and k = String.length sub in
    let rec go i = if i + k > n then None else if String.sub s i k = sub then Some i else go (i + 1) in
    go 0
  in
  let line_of sub src =
    let rec go i = function [] -> failwith ("no line with " ^ sub) | l :: r -> if find_sub sub l <> None then i else go (i + 1) r in
    go 1 (String.split_on_char '\n' src)
  in
  let replace_first a b s =
    match find_sub a s with
    | Some i -> String.sub s 0 i ^ b ^ String.sub s (i + String.length a) (String.length s - i - String.length a)
    | None -> failwith "replace_first"
  in
  reg "refine: no invariant obligation at Error" (fun () ->
    let src = wrap "invariant-error" in
    strs (codes ~file:"invariant-error.nl" src) [];
    let bad = replace_first "(Ok {n n})" "(Ok {n (- n 1)})" src in
    let d = one ~file:"invariant-error.nl" bad in
    Run.eq d.code "refine/violated";
    Run.eq (field "origin" (Option.get d.obligation)) (`String "invariant on `t`");
    Run.eq d.primary.span.start.line (line_of "(Ok {n (- n 1)})" bad));
  reg "refine: fail macro reports the call site" (fun () ->
    let src = wrap "macro-span" in
    let ds = snd (Nl.Driver.check_source ~refine:true ~file:"macro-span.nl" src) in
    strs (List.map (fun (d : Diag.t) -> d.code) ds) [ "error/row-payload-mismatch"; "error/row-payload-mismatch" ];
    List.iter
      (fun (d : Diag.t) ->
        Run.eq d.primary.span.file "macro-span.nl";
        Run.eq d.primary.span.start.line (line_of "(fail Neg 1)" src);
        Run.eq (field "macro" (field "origin" (field "span" (Diag.to_json d)))) (`String "fail"))
      ds);
  (* the overflow-only verdict *)
  let kinds (d : Diag.t) = List.filter_map (fun (f : Diag.fix) -> f.kind) d.fixes in
  let wrap_only (d : Diag.t) = field "wrap_only" (Option.get d.obligation) in
  let tail = "; holds in \xe2\x84\xa4, fails only because the arithmetic may wrap (06 \xc2\xa72.2)" in
  let carries_tail (d : Diag.t) =
    String.ends_with ~suffix:tail d.message || List.exists (fun (_, l) -> l = String.sub tail 2 (String.length tail - 2)) d.secondary
  in
  reg "wrap: unbounded reports wrap_only" (fun () ->
    let ds = Testlib.refine_diags ~file:"unbounded.nl" (wrap "unbounded") in
    strs (List.map (fun (d : Diag.t) -> d.code) ds) [ "refine/postcondition"; "refine/postcondition"; "refine/postcondition"; "refine/postcondition" ];
    List.iter
      (fun (d : Diag.t) ->
        Run.eq (wrap_only d) (`Bool true);
        if not (carries_tail d) then failwith ("no wrap tail on " ^ d.message);
        if String.length d.message > 160 then failwith "headline over 160 bytes";
        if List.mem "weaken_postcondition" (kinds d) then failwith "weaken_postcondition offered")
      ds;
    let nth_kinds = List.map kinds ds in
    List.iter2
      (fun name ks ->
        match (name, ks) with
        | "d", "bound_result" :: _ -> ()
        | ("total" | "total_nonneg" | "e"), "bound_result" :: "bound_length" :: _ -> ()
        | _ -> failwith (name ^ ": " ^ String.concat "," ks))
      [ "total"; "total_nonneg"; "d"; "e" ] nth_kinds);
  reg "wrap: hints name the element of an unrefined list" (fun () ->
    let ds = Testlib.refine_diags ~file:"unbounded.nl" (wrap "unbounded") in
    let d = List.nth ds 3 in
    if not (List.exists (fun (f : Diag.fix) -> f.kind = Some "bound_operand" && find_sub "`h`" f.title <> None) d.fixes) then
      failwith (String.concat " | " (List.map (fun (f : Diag.fix) -> f.title) d.fixes)));
  reg "wrap: bounded passes" (fun () -> strs (codes ~file:"bounded.nl" (wrap "bounded")) []);
  reg "wrap: false is not wrap_only" (fun () ->
    (* the base case ([] 0 > 0) is false in the integers; the inductive step then holds in them, so it is wrap-only *)
    let ds = Testlib.refine_diags ~file:"false.nl" (wrap "false") in
    strs (List.map (fun (d : Diag.t) -> d.code) ds) [ "refine/postcondition"; "refine/postcondition" ];
    let d = List.find (fun (d : Diag.t) -> find_sub "(> 0 (subtotal ls))" d.message <> None) ds in
    Run.eq (wrap_only d) (`Bool false);
    Run.eq (List.hd (kinds d)) "weaken_postcondition");
  let is_z s = find_sub "Bool true)" s <> None in
  reg "wrap: z-check is cached" (fun () ->
    let n = ref 0 in
    Solver.on_script := (fun s -> if is_z s then incr n);
    Fun.protect ~finally:(fun () -> Solver.on_script := ignore) (fun () ->
      ignore (Testlib.refine_diags ~file:"unbounded.nl" (wrap "unbounded"));
      let first = !n in
      if first = 0 then failwith "no z-script sent";
      ignore (Testlib.refine_diags ~file:"unbounded.nl" (wrap "unbounded"));
      Run.eq !n first));
  reg "wrap: no z-check on success" (fun () ->
    let n = ref 0 in
    Solver.on_script := (fun s -> if is_z s then incr n);
    Fun.protect ~finally:(fun () -> Solver.on_script := ignore) (fun () ->
      ignore (Testlib.refine_diags ~file:"bounded.nl" (wrap "bounded"));
      Run.eq !n 0));
  reg "wrap: precondition keeps strengthen first" (fun () ->
    let ds = Testlib.refine_diags ~file:"down.nl" "(fn down ((n : int)) : int (decreases n) (if (= n 0) 0 (down (- n 1))))" in
    let d = List.find (fun (d : Diag.t) -> find_sub "cannot show (< (- n 1) n)" d.message <> None) ds in
    Run.eq d.code "refine/decreases";
    Run.eq (wrap_only d) (`Bool true);
    Run.eq (List.hd (kinds d)) "strengthen_precondition";
    (* the headline is too long for the tail, so it is a secondary label at the primary span *)
    if String.ends_with ~suffix:tail d.message then failwith "tail in the headline";
    (match List.filter (fun (_, l) -> l = String.sub tail 2 (String.length tail - 2)) d.secondary with
     | [ (x, _) ] -> Run.eq x.span d.primary.span
     | l -> failwith (Printf.sprintf "%d tail labels" (List.length l)));
    if not (List.mem "bound_operand" (kinds d)) then failwith "no trailing bound_operand");
  reg "wrap: result refinement gets bound_result" (fun () ->
    let ds = Testlib.refine_diags ~file:"unbounded.nl" (wrap "unbounded") in
    let d = List.find (fun (d : Diag.t) -> find_sub "`total_nonneg`" (Option.fold ~none:"" ~some:(fun o -> match field "origin" o with `String s -> s | _ -> "") d.obligation) <> None) ds in
    Run.eq (wrap_only d) (`Bool true);
    Run.eq (List.hd (kinds d)) "bound_result";
    Run.eq (List.hd d.fixes).title
      "add a bound to the ensures of `total_nonneg`, e.g. (<= result N); a bound in the ensures carries through the recursion")

(* mulw, ground multiplication axioms, * in predicates and measures *)
let init_mul () =
  let wrap n = fixture ("wrap/" ^ n) in
  let has sub s = let n = String.length s and k = String.length sub in let rec go i = i + k <= n && (String.sub s i k = sub || go (i + 1)) in go 0 in
  let wrap_only (d : Diag.t) = field "wrap_only" (Option.get d.obligation) in
  let show_ds ds = String.concat "; " (List.map (fun (d : Diag.t) -> d.code ^ ": " ^ d.message) ds) in
  reg "mul: bounded examples pass" (fun () ->
    let ds = Testlib.refine_diags ~file:"mul.nl" (wrap "mul") in
    if ds <> [] then failwith (show_ds ds ^ "\n" ^ String.concat "\n" (List.map (fun d -> Yojson.Safe.to_string (Diag.to_json d)) ds)));
  reg "mul: unbounded is wrap_only with operand hints" (fun () ->
    let d = one ~file:"mul-unbounded.nl" (wrap "mul-unbounded") in
    Run.eq (wrap_only d) (`Bool true);
    let ops = List.filter_map (fun (f : Diag.fix) -> if f.kind = Some "bound_operand" then Some f.title else None) d.fixes in
    if not (List.exists (has "`qty`") ops && List.exists (has "`unit_price`") ops) then
      failwith (String.concat " | " (List.map (fun (f : Diag.fix) -> f.title) d.fixes));
    match field "mul_instances" (Option.get d.obligation) with `Int n when n > 0 -> () | j -> failwith ("mul_instances: " ^ Yojson.Safe.to_string j));
  reg "mul: contradiction refuted" (fun () ->
    (* [f]: under an unguarded (= v (mul a b)) with (in_range v), (mul a b) > 2c >= 2^62
       contradicts in_range, so ensures false would be proved; with [mulw] and the bridge it is refuted.
       [g] multiplies two operands of at least 2^32 and is refuted under either encoding, so it does
       not separate the encodings. *)
    let ds = Testlib.refine_diags ~file:"mul-contradiction.nl" (wrap "mul-contradiction") in
    strs (List.map (fun (d : Diag.t) -> d.code) ds) [ "refine/postcondition"; "refine/postcondition" ];
    let of_fn n = List.filter (fun (d : Diag.t) -> field "origin" (Option.get d.obligation) = `String (Printf.sprintf "postcondition of `%s`" n)) ds in
    List.iter
      (fun n -> match of_fn n with [ d ] -> Run.eq (wrap_only d) (`Bool false) | l -> failwith (Printf.sprintf "%s: %d diagnostics" n (List.length l)))
      [ "f"; "g" ]);
  reg "mul: surface prints *" (fun () ->
    let d = one "(fn f ((a : int) (b : int)) : int (ensures (>= (* a b) 0)) 0)" in
    let step = List.find (fun (f : Diag.fix) -> f.kind = Some "add_assert_step") d.fixes in
    if not (has "(* a b)" step.title) || has "(mul" step.title || has "(mul" d.message then failwith (d.message ^ " | " ^ step.title);
    (match field "goal" (Option.get d.obligation) with `String g when has "(mul a b)" g -> () | j -> failwith ("obligation goal: " ^ Yojson.Safe.to_string j));
    (* the suggested assert is valid nl *)
    let pre = "add " and post = " before the failing expression" in
    let t = step.title in
    let assert_ = String.sub t (String.length pre) (String.length t - String.length pre - String.length post) in
    let src = Printf.sprintf "(fn f ((a : int) (b : int)) : int (do %s 0))" assert_ in
    let ds = snd (Driver.check_source ~refine:false ~file:"t.nl" src) in
    match List.filter (fun (d : Diag.t) -> String.starts_with ~prefix:"type/" d.code) ds with
    | [] -> ()
    | l -> failwith (src ^ ": " ^ String.concat "; " (List.map (fun (d : Diag.t) -> d.code ^ " " ^ d.message) l)));
  reg "mul: bounds in either orientation" (fun () ->
    strs
      (codes
         "(fn f ((a : {x : int | (and (<= 0 x) (<= x 10))}) (b : {y : int | (and (<= 0 y) (<= y 10))})) : {r : int | (and (<= 0 r) (<= r 100))} (* a b))")
      [];
    (* discriminating: only the flipped (<= 2 x) and (>= 10 x) bound a and b, so 4 <= ab <= 100 needs both *)
    strs
      (codes
         "(fn g ((a : {x : int | (and (<= 2 x) (>= 10 x))}) (b : {y : int | (and (<= 2 y) (>= 10 y))})) : {r : int | (and (<= 4 r) (<= r 100))} (* a b))")
      []);
  reg "mul: strict bounds, mirror sign, products through a join" (fun () ->
    (* strict literal bounds feed the bound instances, as (< x 11) means (<= x 10) *)
    strs
      (codes
         "(fn f ((a : {x : int | (and (> x 0) (< x 11))}) (b : {y : int | (and (> y 0) (< y 11))})) : {r : int | (and (>= r 1) (<= r 100))} (* a b))")
      [];
    (* the mirror sign instance (a <= 0, b >= 0 gives a·b <= 0) in ℤ, and wrap_only for the program product *)
    strs (codes "(fn g ((a : {x : int | (<= x 0)}) (b : {y : int | (>= y 0)})) : int (ensures (<= (* a b) 0)) 0)") [];
    Run.eq (wrap_only (one "(fn g ((a : {x : int | (<= x 0)}) (b : {y : int | (>= y 0)})) : int (ensures (<= result 0)) (* a b))")) (`Bool true);
    (* a product joined through a let-bound match gets the instances in the κ queries *)
    strs
      (codes
         "(fn h ((a : {x : int | (and (<= 0 x) (<= x 1000))}) (b : {x : int | (and (<= 0 x) (<= x 1000))}) (c : bool)) : int\n\
         \  (ensures (<= result 1000000))\n\
         \  (let ((p (match c (true (* a b)) (false (* b a))))) p))")
      []);
  reg "mul: no model values in a product headline" (fun () ->
    (* a model over mul/mulw may be no execution (read 2·4 against 99), so the
       headline names no values; the counterexample keeps them, flagged may_be_spurious *)
    let d =
      one "(fn f ((a : {x : int | (and (<= 0 x) (<= x 10))}) (b : {y : int | (and (<= 0 y) (<= y 10))})) : {r : int | (<= r 99)} (* a b))"
    in
    if has "fails for" d.message then failwith d.message;
    match d.counterexample with
    | Some (`Assoc l) -> Run.eq (List.assoc "may_be_spurious" l) (`Bool true)
    | _ -> failwith "no counterexample");
  reg "mul: literal factor stays exact" (fun () ->
    let src = "(fn f ((x : {x : int | (and (<= 0 x) (<= x 10))})) : {r : int | (<= r 30)} (* 3 x))" in
    strs (codes src) [];
    let a = Driver.analyse ~file:"t.nl" src in
    let f = Option.get a.tast in
    let ctx = Vc.make ~measures:(Ast.measure_names a.core) f in
    let fn = List.find_map (function Tast.TFn fs -> List.find_opt (fun (g : Tast.fn) -> g.name = "f") fs | _ -> None) f.tops |> Option.get in
    let obs, _ = Vc.check_fn ctx fn in
    if obs = [] then failwith "expected the result obligation";
    List.iter
      (fun (o : Vc.obligation) ->
        List.iter (fun h -> let s = Logic.to_string h in if has "mulw" s || has "(mul " s then failwith ("product reached the hypotheses: " ^ s)) o.hyps)
      obs);
  reg "mul: congruence kept" (fun () ->
    strs (codes "(fn f ((a : int) (b : int)) : bool (ensures result) (= (* a b) (* a b)))") []);
  reg "mul: products in contracts and asserts" (fun () ->
    strs
      (codes
         "(fn f ((a : {x : int | (and (<= 0 x) (<= x 1000))}) (b : {y : int | (and (<= 0 y) (<= y 1000))})) : int\n\
         \  (ensures (and (= result (* a b)) (<= result 1000000)))\n\
         \  (do (assert (>= (* a b) 0)) (* a b)))")
      [];
    strs (codes "(fn g ((a : int) (b : int)) : int (requires (> (* a b) 0)) (ensures (= result (* b a))) (* a b))") [ "refine/postcondition" ])

(* Measax, parametric-measure instances from constructor facts *)
let init_param () =
  let param name = Testlib.refine_diags ~file:(name ^ ".nl") (fixture ("param/" ^ name)) in
  let codes_of ds = List.map (fun (d : Diag.t) -> d.code) ds in
  let kinds (d : Diag.t) = List.filter_map (fun (f : Diag.fix) -> f.kind) d.fixes in
  let origin (d : Diag.t) = match field "origin" (Option.get d.obligation) with `String s -> s | _ -> "" in
  let show_ds ds = String.concat "; " (List.map (fun (d : Diag.t) -> d.code ^ ": " ^ d.message) ds) in
  let none name = let ds = param name in if ds <> [] then failwith (show_ds ds) in
  reg "param: all-le passes" (fun () -> none "all-le");
  reg "param: let alias passes" (fun () -> none "alias");
  reg "param: record update passes" (fun () -> none "update");
  reg "param: unmatched list fails with match_to_unfold first" (fun () ->
    let ds = param "unmatched" in
    strs (codes_of ds) [ "refine/postcondition" ];
    Run.eq (List.hd (kinds (List.hd ds))) "match_to_unfold");
  reg "param: measure_instances present and capped" (fun () ->
    match param "cap" with
    | [ d ] -> Run.eq (field "measure_instances" (Option.get d.obligation)) (`Int 64)
    | ds -> failwith (show_ds ds));
  reg "param: no measure_instances on n=0 file" (fun () ->
    let ds = Testlib.refine_diags ~file:"unbounded.nl" (fixture "wrap/unbounded") in
    if ds = [] then failwith "expected diagnostics";
    List.iter (fun (d : Diag.t) -> Run.eq (field "measure_instances" (Option.get d.obligation)) `Null) ds);
  reg "param: sum non-negativity only when parameter-independent" (fun () ->
    let ds = param "sum-nonneg" in
    strs (codes_of ds) [ "refine/postcondition" ];
    Run.eq (origin (List.hd ds)) "postcondition of `g`");
  reg "param: abstract measure yields no instances outside its module" (fun () ->
    let ds = param "abstract" in
    strs (codes_of ds) [ "refine/postcondition" ];
    Run.eq (origin (List.hd ds)) "postcondition of `client`");
  reg "param: substitution is simultaneous (extra named like a pattern variable)" (fun () ->
    let ds = param "capture" in
    strs (codes_of ds) [ "refine/postcondition" ];
    Run.eq (origin (List.hd ds)) "postcondition of `bad`");
  reg "param: bool extra parameter" (fun () ->
    let ds = param "bool-extra" in
    strs (codes_of ds) [ "refine/postcondition" ];
    Run.eq (origin (List.hd ds)) "postcondition of `neg1`";
    (* the measure did unfold (its instance is a hypothesis): matching is not the fix *)
    if List.mem "match_to_unfold" (kinds (List.hd ds)) then failwith (String.concat ", " (kinds (List.hd ds))));
  reg "param: a pattern variable shadows an extra of the same name" (fun () ->
    let ds = param "shadow" in
    strs (codes_of ds) [ "refine/postcondition" ];
    Run.eq (origin (List.hd ds)) "postcondition of `bad`");
  reg "param: only top-level equalities join classes; arm facts stay in the arm" (fun () ->
    let ds = param "cond" in
    strs (List.map origin ds) [ "assert"; "assert"; "assert" ];
    (* guarded (=>), orr (or) and escaped fail; uncond passes *)
    strs (List.map (fun (d : Diag.t) -> string_of_int d.primary.span.start.line) ds) [ "6"; "10"; "18" ];
    strs (codes_of ds) [ "refine/violated"; "refine/violated"; "refine/violated" ]);
  reg "param: instance field reads get their refined facts" (fun () -> none "fields");
  reg "param: transparent parametric record measure" (fun () ->
    let ds = param "transparent" in
    strs (codes_of ds) [ "refine/postcondition" ];
    Run.eq (origin (List.hd ds)) "postcondition of `tight`")

(* a pred in contracts and in other preds *)
let init_pred () =
  let pf n = fixture ("pred/" ^ n) in
  reg "pred: usable in ensures" (fun () -> strs (codes ~file:"in-ensures.nl" (pf "in-ensures")) []);
  reg "pred: usable inside pred" (fun () -> strs (codes ~file:"in-pred.nl" (pf "in-pred")) []);
  reg "pred: cycle rejected" (fun () ->
    strs (List.map (fun (d : Diag.t) -> d.message) (Testlib.refine_diags ~file:"cycle.nl" (pf "cycle"))) [ "predicate `p` is recursive through `q`" ])

(* a pred in assert, assume, a signature invariant and program code; a diamond of preds, self recursion *)
let init_pred2 () =
  let pf n = fixture ("pred/" ^ n) in
  let ds n = Testlib.refine_diags ~file:(n ^ ".nl") (pf n) in
  let msgs n = List.map (fun (d : Diag.t) -> d.code ^ ": " ^ d.message) (ds n) in
  reg "pred: usable in assert and assume" (fun () ->
    (* g proves; h's assert of (pos n) fails with n=0 *)
    match ds "assert-assume" with
    | [ d ] -> Run.eq d.code "refine/violated"; Run.eq (string_of_int d.primary.span.start.line) "7"
    | l -> failwith (String.concat "; " (msgs "assert-assume") ^ Printf.sprintf " (%d)" (List.length l)));
  reg "pred: usable in a signature invariant" (fun () ->
    match ds "invariant" with
    | [ d ] -> Run.eq d.code "refine/violated"
    | _ -> failwith (String.concat "; " (msgs "invariant")));
  reg "pred: in program code stays type/unbound" (fun () ->
    strs (Testlib.codes (pf "program-code")) [ "type/unbound" ]);
  reg "pred: a diamond of preds is not a cycle" (fun () -> strs (msgs "diamond") []);
  reg "pred: self recursion rejected" (fun () ->
    strs (msgs "self") [ "refine/bad-pred: predicate `p` is recursive through `p`" ])

(* forall / exists / sum sugar lowered to generated parametric measures *)
let init_quant () =
  let quant n = (n, fixture ("quant/" ^ n)) in
  (* every diagnostic, not only refine/*: a sugar the parser or typer rejects must not pass silently *)
  let diags (n, src) =
    List.filter (fun (d : Diag.t) -> not (List.mem d.code Testlib.gate_codes)) (Diag.sort (snd (Driver.check_source ~refine:true ~file:(n ^ ".nl") src)))
  in
  let codes q = List.map (fun (d : Diag.t) -> d.code) (diags q) in
  let msgs q = List.map (fun (d : Diag.t) -> d.message) (diags q) in
  let obligation_json q =
    match diags q with
    | d :: _ -> Option.get d.obligation
    | [] -> failwith "expected a diagnostic with an obligation"
  in
  let strings = function `List l -> List.map (function `String s -> s | _ -> "") l | _ -> [] in
  let defs o =
    List.map
      (fun s -> match String.index_opt s '=' with Some i -> (String.trim (String.sub s 0 i), String.trim (String.sub s (i + 1) (String.length s - i - 1))) | None -> (s, ""))
      (strings (field "defs" o))
  in
  let hyps o = strings (field "hypotheses" o) in
  let find_sub sub s =
    let n = String.length s and k = String.length sub in
    let rec go i = if i + k > n then None else if String.sub s i k = sub then Some i else go (i + 1) in
    go 0
  in
  reg "quant: forall with record parameter passes" (fun () -> strs (codes (quant "forall-param")) []);
  reg "quant: exists passes" (fun () -> strs (codes (quant "exists")) []);
  reg "quant: sum passes" (fun () -> strs (codes (quant "sum")) []);
  reg "quant: same pred in lemma and caller shares one symbol" (fun () ->
    let o = obligation_json (quant "shared-pred") in
    Run.eq (List.length (List.filter (fun (k, _) -> String.starts_with ~prefix:"%forall_" k) (defs o))) 1);
  reg "quant: nested is bad-pred" (fun () ->
    strs (msgs (quant "nested")) [ "nested quantifiers are not supported in v0; declare a measure for the inner one" ]);
  reg "quant: list in body is bad-pred" (fun () ->
    strs (msgs (quant "list-in-body")) [ "the body of `forall` may not mention the list `l` itself; bind what you need to a parameter" ]);
  reg "quant: a measure named sum is still a measure" (fun () -> strs (codes (quant "measure-named-sum")) []);
  reg "quant: hypotheses print the sugar" (fun () ->
    let o = obligation_json (quant "forall-param-fail") in
    if not (List.exists (fun h -> find_sub "(forall ((x : line)) (. o lines)" h <> None) (hyps o)) then
      failwith (String.concat " | " (hyps o)));
  reg "quant: the defs entry is the sugar as written; nothing else shows a %" (fun () ->
    let q = quant "forall-param-fail" in
    let o = obligation_json q in
    strs (List.map (fun (k, v) -> k ^ " = " ^ v) (defs o)) [ "%forall_1 = (forall ((x : line)) (. o lines) (<= (. x qty) (. o cap)))" ];
    List.iter
      (fun (d : Diag.t) ->
        let strip = function `Assoc l -> `Assoc (List.filter (fun (k, _) -> k <> "defs") l) | j -> j in
        let j = Yojson.Safe.to_string (Diag.to_json { d with obligation = Option.map strip d.obligation }) in
        if String.contains j '%' then failwith j)
      (diags q));
  reg "quant: a sig and its module share the symbol; signatures are numbered first" (fun () ->
    match diags (quant "sig") with
    | [ d ] ->
        Run.eq d.code "refine/violated";
        strs (List.map (fun (k, v) -> k ^ " = " ^ v) (defs (Option.get d.obligation))) [ "%forall_1 = (forall ((x : line)) ls (<= (. x qty) 5))" ]
    | ds -> failwith (String.concat "; " (List.map (fun (d : Diag.t) -> d.code ^ ": " ^ d.message) ds)));
  reg "quant: the binder's type must be the list's element type (refinement types)" (fun () ->
    let at (d : Diag.t) = Printf.sprintf "%d:%d %s: %s" d.primary.span.start.line d.primary.span.start.col d.code d.message in
    strs (List.map at (diags (quant "wrong-elem")))
      [ "2:40 refine/bad-pred: the binder of `forall` is `(x : string)` but `l` is a `(list int)`";
        "3:44 refine/bad-pred: the binder of `sum` is `(x : int)` but `l` is a `(list string)`" ]);
  reg "quant: the binder's type must be the list's element type (contracts)" (fun () ->
    match diags (quant "wrong-elem-contract") with
    | [ d ] -> Run.eq d.code "type/mismatch"; Run.eq d.primary.span.start.line 2
    | ds -> failwith (String.concat "; " (List.map (fun (d : Diag.t) -> d.code ^ ": " ^ d.message) ds)));
  reg "quant: the printed binder is renamed when a parameter mentions it" (fun () ->
    match diags (quant "capture") with
    | [ d ] ->
        let shown = d.message :: List.map (fun (x : Diag.fix) -> x.title) d.fixes @ hyps (Option.get d.obligation) in
        if find_sub "(forall ((y' : int)) [(+ 0 100)] (<= y' y))" d.message = None then failwith d.message;
        List.iter (fun s -> if find_sub "(<= y y)" s <> None then failwith s) shown;
        Run.eq (List.exists (fun (x : Diag.fix) -> x.title = "add (assert (forall ((y' : int)) [(+ 0 100)] (<= y' y))) before the failing expression") d.fixes) true
    | ds -> failwith (String.concat "; " (List.map (fun (d : Diag.t) -> d.code ^ ": " ^ d.message) ds)));
  reg "quant: no defs key without a quantifier" (fun () ->
    let ds = Testlib.refine_diags ~file:"unbounded.nl" (fixture "wrap/unbounded") in
    if ds = [] then failwith "expected diagnostics";
    List.iter (fun (d : Diag.t) -> Run.eq (field "defs" (Option.get d.obligation)) `Null) ds)

(* the lemma form *)
let init_lemma () =
  let lemma n = (n, fixture ("lemma/" ^ n)) in
  let diags (n, src) =
    List.filter (fun (d : Diag.t) -> not (List.mem d.code Testlib.gate_codes)) (Diag.sort (snd (Driver.check_source ~refine:true ~file:(n ^ ".nl") src)))
  in
  let codes q = List.map (fun (d : Diag.t) -> d.code) (diags q) in
  let msgs q = List.map (fun (d : Diag.t) -> d.message) (diags q) in
  reg "lemma: sum bound proved and used (a recursive lemma call in a match-arm tail is fine)" (fun () -> strs (codes (lemma "sum-bound")) []);
  reg "lemma: in value position" (fun () ->
    strs (msgs (lemma "in-value")) [ "lemma `total_eq` can only be called as a statement; its result is a proof, not a value" ]);
  reg "lemma: last of do outside a lemma" (fun () -> strs (codes (lemma "last-of-do")) [ "refine/lemma-in-value" ]);
  reg "lemma: argument must be an atom" (fun () ->
    strs (msgs (lemma "arg-expr")) [ "a lemma argument must be a binder, a literal or an immutable field read; bind `(+ n 1)` with `let` first" ]);
  reg "lemma: a sig lemma's requires is the lemma's precondition" (fun () ->
    match diags (lemma "sig-requires") with
    | [ d ] ->
        Run.eq d.message "cannot show (> n 0) for the requires of lemma `M.pos`; fails for n=0";
        Run.eq (field "origin" (Option.get d.obligation)) (`String "precondition of lemma `M.pos`")
    | ds -> failwith (String.concat "; " (List.map (fun (d : Diag.t) -> d.code ^ ": " ^ d.message) ds)));
  reg "lemma: partial rejected" (fun () -> strs (codes (lemma "partial")) [ "total/lemma-partial" ]);
  reg "lemma: impure rejected" (fun () -> strs (codes (lemma "impure")) [ "total/lemma-impure" ]);
  reg "lemma: bodiless .nli lemma counts as assumed" (fun () ->
    let file = Filename.concat (Run.repo_root ()) "nl/tests/unit/refine/lemma/nli-lemma.nl" in
    let a = Driver.analyse ~refine:true ~file (fixture "lemma/nli-lemma") in
    strs (List.map (fun (d : Diag.t) -> d.code) (List.filter (fun (d : Diag.t) -> not (List.mem d.code Testlib.gate_codes)) a.diags)) [];
    Run.eq a.trust.assumed 1;
    Run.eq a.trust.nli_refined 0)

(* transitive totality and purity, contracts as value positions,
   deny-assume, Contracts, a parameterless lemma *)
let init_lemma_purity () =
  let lemma n = (n, fixture ("lemma/" ^ n)) in
  let diags ?(deny_assume = false) (n, src) =
    List.filter (fun (d : Diag.t) -> not (List.mem d.code Testlib.gate_codes))
      (Diag.sort (snd (Driver.check_source ~refine:true ~deny_assume ~file:(n ^ ".nl") src)))
  in
  let msgs ?deny_assume q = List.map (fun (d : Diag.t) -> d.code ^ ": " ^ d.message) (diags ?deny_assume q) in
  reg "lemma: a partial fn reached through a total one is rejected" (fun () ->
    strs (msgs (lemma "partial-transitive")) [ "total/lemma-partial: a lemma must be total: `bad` reaches the partial `spin` through `mid`" ]);
  reg "lemma: a call through a function-typed parameter is rejected" (fun () ->
    strs (msgs (lemma "partial-higher-order")) [ "total/lemma-partial: a lemma may not bind functions: `g` has type `(-> int int)`" ]);
  reg "lemma: a call of a functor parameter's val is rejected" (fun () ->
    strs (msgs (lemma "partial-functor")) [ "total/lemma-partial: a lemma may call only top-level fns, lemmas and pure prelude items; `B.g` is a signature value" ]);
  reg "lemma: purity over the callees" (fun () ->
    strs (msgs (lemma "impure-transitive"))
      [ "total/lemma-impure: a lemma must be pure: `sneaky` writes mutable state through `bump`";
        "total/lemma-impure: a lemma must be pure: `sneaky2` reads the global mutable `counter`" ]);
  reg "lemma: a contract or assert predicate is a value position" (fun () ->
    strs (List.map (fun (d : Diag.t) -> Printf.sprintf "%d %s" d.primary.span.start.line d.code) (diags (lemma "contract")))
      [ "2 refine/lemma-in-value"; "3 refine/lemma-in-value" ]);
  reg "lemma: a parameterless lemma is rejected at the declaration" (fun () ->
    strs (msgs (lemma "zero-param")) [ "parse/bad-form: a lemma needs at least one parameter" ]);
  reg "lemma: --deny-assume denies a .nli lemma call" (fun () ->
    let file = Filename.concat (Run.repo_root ()) "nl/tests/unit/refine/lemma/nli-lemma.nl" in
    let a = Driver.analyse ~refine:true ~deny_assume:true ~file (fixture "lemma/nli-lemma") in
    strs (List.map (fun (d : Diag.t) -> d.code ^ ": " ^ d.message) (List.filter Diag.is_error a.diags))
      [ "refine/assume-denied: lemma `dbl_ge` is assumed from `nli-lemma.nli`" ]);
  reg "lemma: the Contracts metric excludes lemmas" (fun () ->
    let a = Driver.analyse ~file:"lemma-and-fn.nl" (fixture "lemma/lemma-and-fn") in
    Run.eq a.contracts.fns 1;
    Run.eq a.contracts.contracted 1)

(* the call-head whitelist *)
let init_lemma_fields () =
  let lemma n = (n, fixture ("lemma/" ^ n)) in
  let msgs (n, src) =
    List.map (fun (d : Diag.t) -> d.code ^ ": " ^ d.message)
      (List.filter (fun (d : Diag.t) -> not (List.mem d.code Testlib.gate_codes)) (Diag.sort (snd (Driver.check_source ~refine:true ~file:(n ^ ".nl") src))))
  in
  let w = "a lemma may call only top-level fns, lemmas and pure prelude items" in
  reg "lemma: a call through a field read is rejected" (fun () ->
    strs (msgs (lemma "call-field")) [ "total/lemma-partial: a lemma may not bind functions: `b` has type `box`" ]);
  reg "lemma: a shadowing let does not exempt a parameter" (fun () ->
    strs (msgs (lemma "call-shadow")) [ "total/lemma-partial: a lemma may not bind functions: `g` has type `(-> int int)`" ]);
  reg "lemma: a prelude mutator is not pure, directly or through a fn" (fun () ->
    strs (msgs (lemma "impure-prelude"))
      [ "total/lemma-impure: " ^ w ^ "; `Array.set?` is not pure (in `poke`)"; "total/lemma-impure: " ^ w ^ "; `Array.set?` is not pure" ]);
  reg "lemma: top-level total fns and (pure) prelude items are callable" (fun () -> strs (msgs (lemma "whitelist-ok")) [])

(* a unit result's ensures is obliged; passed function values *)
let init_lemma_ensures () =
  let lemma n = (n, fixture ("lemma/" ^ n)) in
  let msgs (n, src) =
    List.map (fun (d : Diag.t) -> d.code ^ ": " ^ d.message)
      (List.filter (fun (d : Diag.t) -> not (List.mem d.code Testlib.gate_codes)) (Diag.sort (snd (Driver.check_source ~refine:true ~file:(n ^ ".nl") src))))
  in
  reg "lemma: a lemma proving false fails its postcondition" (fun () ->
    strs (msgs (lemma "post-false")) [ "refine/postcondition: cannot show false for the result of lemma `bad`" ]);
  reg "lemma: an unestablished ensures over the parameters fails" (fun () ->
    strs (msgs (lemma "post-param")) [ "refine/postcondition: cannot show (> n 0) for the result of lemma `bad`; fails for n=0" ]);
  reg "refine: a unit fn's ensures is obliged" (fun () ->
    strs (msgs (lemma "post-unit-fn")) [ "refine/postcondition: cannot show (> n 0) for the result of `bad`; fails for n=0" ]);
  reg "lemma: a recursive lemma's false ensures fails in its base case" (fun () ->
    strs (msgs (lemma "post-recursive"))
      [ "refine/postcondition: cannot show (< (count_m ls) 0) for the result of lemma `count_nonneg`; fails for (count_m ls)=0" ]);
  reg "lemma: an application result passed as a function is rejected" (fun () ->
    strs (msgs (lemma "pass-computed")) [ "total/lemma-partial: a lemma may not bind functions: `fs` has type `(list (-> int int))`" ]);
  reg "lemma: a function taken out of a parameter is rejected" (fun () ->
    strs (msgs (lemma "pass-computed2"))
      [ "total/lemma-partial: a lemma may not bind functions: `o` has type `(option (-> int int))`" ]);
  reg "lemma: a (pure) prelude item may be passed as a function" (fun () -> strs (msgs (lemma "pass-pure")) []);
  reg "lemma: a deref through a local alias is impure" (fun () ->
    strs (msgs (lemma "deref-alias")) [ "total/lemma-impure: a lemma must be pure: `peek` reads mutable state" ])

let init_refined_unit () =
  let lemma n = (n, fixture ("lemma/" ^ n)) in
  let msgs (n, src) =
    List.map (fun (d : Diag.t) -> d.code ^ ": " ^ d.message)
      (List.filter (fun (d : Diag.t) -> not (List.mem d.code Testlib.gate_codes)) (Diag.sort (snd (Driver.check_source ~refine:true ~file:(n ^ ".nl") src))))
  in
  reg "refine: a refined unit result type is obliged" (fun () ->
    strs (msgs (lemma "unit-type")) [ "refine/postcondition: cannot show false for the result of `bad`" ]);
  reg "refine: a refined unit record field is obliged" (fun () ->
    strs (msgs (lemma "unit-field")) [ "refine/violated: cannot show false for field `w` of box" ]);
  reg "refine: a refined unit constructor payload is obliged" (fun () ->
    strs (msgs (lemma "unit-payload")) [ "refine/violated: cannot show false for argument 1 of constructor W" ]);
  reg "lemma: a lemma cannot prove false from a refined unit" (fun () ->
    strs (msgs (lemma "unit-lemma")) [ "refine/postcondition: cannot show false for the result of `tok`" ]);
  reg "lemma: a binder holding functions inside data is rejected" (fun () ->
    strs (msgs (lemma "bind-list-fn")) [ "total/lemma-partial: a lemma may not bind functions: `fs` has type `(list (-> int int))`" ]);
  reg "lemma: a (pure) unrefined .nli item is callable and not counted" (fun () ->
    let file = Filename.concat (Run.repo_root ()) "nl/tests/unit/refine/lemma/nli-pure.nl" in
    let a = Driver.analyse ~refine:true ~file (fixture "lemma/nli-pure") in
    strs (List.map (fun (d : Diag.t) -> d.code) (List.filter (fun (d : Diag.t) -> not (List.mem d.code Testlib.gate_codes)) a.diags)) [];
    Run.eq a.trust.assumed 0;
    Run.eq a.trust.nli_refined 0)

let init_lemma_globals () =
  let lemma n = (n, fixture ("lemma/" ^ n)) in
  let msgs (n, src) =
    List.map (fun (d : Diag.t) -> d.code ^ ": " ^ d.message)
      (List.filter (fun (d : Diag.t) -> not (List.mem d.code Testlib.gate_codes)) (Diag.sort (snd (Driver.check_source ~refine:true ~file:(n ^ ".nl") src))))
  in
  let r = "total/lemma-partial: a lemma may not use values that carry functions" in
  reg "lemma: a global val holding functions is rejected" (fun () ->
    strs (msgs (lemma "ref-val")) [ r ^ ": `gfs` has type `(list (-> int int))`" ]);
  reg "lemma: a global val holding impure functions is rejected" (fun () ->
    strs (msgs (lemma "ref-val-impure")) [ r ^ ": `gfs` has type `(list (-> int int))`" ]);
  reg "lemma: such a val reached through a fn is rejected" (fun () ->
    strs (msgs (lemma "ref-val-fn")) [ r ^ ": `gfs` has type `(list (-> int int))` (in `mk`)" ]);
  reg "lemma: a field read of a global record val holding functions is rejected" (fun () ->
    strs (msgs (lemma "ref-val-record")) [ r ^ ": `gb` has type `box`" ]);
  reg "lemma: a functor parameter's val holding functions is rejected" (fun () ->
    strs (msgs (lemma "ref-sig")) [ r ^ ": `B.fs` has type `(list (-> int int))`" ]);
  reg "lemma: a global val of a first-order type may be read" (fun () -> strs (msgs (lemma "ref-val-ok")) [])

let () =
  reg "fold: fold_opaque ranked first" (fun () ->
    let ds = Testlib.refine_diags ~file:"fold-sum.nl" (fixture "fold-sum") in
    match ds with
    | [ d ] -> (
        match d.fixes with
        | f :: _ ->
            Run.eq f.kind (Some "fold_opaque");
            Run.eq ~show:Fun.id f.title
              "the logic does not see through `List.fold_left`; write the loop as a structurally recursive `fn` with an `ensures` (or a `measure`)";
            Run.eq f.edits []
        | [] -> failwith "no fixes")
    | _ -> failwith "expected one diagnostic")
