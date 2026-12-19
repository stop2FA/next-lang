(* Modules and refinements (M5; spec 06 §7.5, §13 Example 6): refined sig vals checked per
   val by refined subtyping, abstract measures, signature invariants, functors. Needs z3; skipped
   when it is not on PATH. *)
open Nl

let reg name f = Test_refine.reg name f
let fixture = Test_refine.fixture
let strs = Run.eq ~show:(fun l -> "[" ^ String.concat "; " l ^ "]")
let codes ?file src = Testlib.refine_codes ?file src
let field = Test_refine.field
let one = Test_refine.one

let origin (d : Diag.t) = match d.obligation with Some o -> ( match field "origin" o with `String s -> s | _ -> "") | None -> ""
let origins src = List.map (fun (d : Diag.t) -> d.code ^ " " ^ origin d) (Testlib.refine_diags src)

(* [src] with [a] replaced by [b] (exactly once). *)
let edit a b src =
  let n = String.length a in
  let rec find i = if i + n > String.length src then failwith ("edit: not found: " ^ a) else if String.sub src i n = a then i else find (i + 1) in
  let i = find 0 in
  String.sub src 0 i ^ b ^ String.sub src (i + n) (String.length src - i - n)

let init () =
  reg "modules refine: Example 6 of 06 §13 proves with zero diagnostics" (fun () ->
    strs (codes ~file:"ex6.nl" (fixture "ex6")) []);
  reg "modules refine: a third send fails refine/precondition, (quota c2) = 0" (fun () ->
    let d = one (fixture "ex6-third-send") in
    Run.eq d.code "refine/precondition";
    Run.eq (origin d) "precondition of argument 1 of send";
    let ob = Option.get d.obligation and cx = Option.get d.counterexample in
    (* the client opened Conn: its measure reads as the client spells it (06 §13 Example 6) *)
    Run.eq (field "goal" ob) (`String "(> (quota c2) 0)");
    Run.eq (field "(quota c2)" (field "model" cx)) (`Int 0);
    Run.contains d.message "cannot show (> (quota c2) 0) for argument 1 of send");
  reg "modules refine: a definition promising less than its sig val is refine/violated (covariant result)" (fun () ->
    let d = one (fixture "ex6-weak-sig") in
    Run.eq d.code "refine/violated";
    Run.eq (origin d) "signature of `Conn.send`";
    Run.contains d.message "cannot show (= (Conn.quota result) (- (Conn.quota c) 1)) for signature of `Conn.send`");
  reg "modules refine: a definition requiring more than its sig val is refine/violated (contravariant parameters)" (fun () ->
    let src = edit "(fn send ((c : {c : (conn opened) | (> (quota c) 0)})" "(fn send ((c : {c : (conn opened) | (> (quota c) 1)})" (fixture "ex6") in
    strs (origins src) [ "refine/violated signature of `Conn.send`" ];
    let src = edit "  (fn close ((c : (conn opened))) : (conn closed)" "  (fn close ((c : (conn opened))) : (conn closed) (requires (> (quota c) 0))" (fixture "ex6") in
    strs (origins src) [ "refine/violated signature of `Conn.close`" ];
    (* the invariant is a hypothesis of the sig's parameters: requiring it is no stronger *)
    let src = edit "  (fn close ((c : (conn opened))) : (conn closed)" "  (fn close ((c : (conn opened))) : (conn closed) (requires (>= (quota c) 0))" (fixture "ex6") in
    strs (origins src) []);
  reg "modules refine: named-argument dependencies are substituted on both sides" (fun () ->
    let m body_q = Printf.sprintf "(module M (sig (val f : (-> (a : int) (b : {b : int | (> b a)}) {r : int | (> r a)}))) (fn f ((x : int) (y : {y : int | %s})) : {r : int | (= r y)} y))" body_q in
    strs (codes (m "(> y x)")) [];
    strs (codes (m "(> y (+ x 1))")) [ "refine/violated" ]);
  reg "modules refine: clients see only the sig type" (fun () ->
    let m = "(module M (sig (val f : (-> (x : int) int))) (fn f ((x : int)) : {r : int | (= r x)} x)\n  (fn g ((u : unit)) : unit (let ((y (f 1))) (assert (= y 1)))))\n" in
    strs (codes m) [];
    strs (origins (m ^ "(fn h ((u : unit)) : unit (let ((y (M.f 1))) (assert (= y 1))))")) [ "refine/violated assert" ];
    (* and a call from outside checks the sig's parameter refinement, not the definition's *)
    let m = "(module N (sig (val f : (-> (x : {x : int | (> x 0)}) int))) (fn f ((x : int)) : int x))\n" in
    strs (origins (m ^ "(fn h ((u : unit)) : int (N.f 0))")) [ "refine/precondition precondition of argument 1 of N.f" ]);
  reg "modules refine: the module breaking its invariant is refine/violated \"invariant on `(conn opened)`\"" (fun () ->
    let d = one (fixture "ex6-invariant") in
    Run.eq d.code "refine/violated";
    Run.eq (origin d) "invariant on `(conn opened)`";
    Run.eq d.expected (Some "{c : (conn opened) | (<= 0 (quota c))}");
    Run.eq (field "(quota c)" (field "model" (Option.get d.counterexample))) (`Int 0));
  reg "modules refine: a call inside the module to a fn its sig shows establishes the invariant" (fun () ->
    let src =
      edit "  (fn close ((c : (conn opened))) : (conn closed)"
        "  (fn leak ((h : string)) : (conn closed) (close {host h left -1}))\n  (fn close ((c : (conn opened))) : (conn closed)"
        (edit "    (val drop : (-> (c : (conn opened)) (conn opened)))\n" ""
           (edit "  (fn drop ((c : (conn opened))) : (conn opened)\n    {c with left (- (. c left) 1)})\n" "" (fixture "ex6-invariant")))
    in
    strs (origins src) [ "refine/violated invariant on `(conn opened)`" ]);
  reg "modules refine: clients assume the invariant; without it the client's assert fails" (fun () ->
    strs (codes (fixture "ex6-client")) [];
    let src = edit "    (invariant ((c : (conn opened))) (<= 0 (quota c)))\n" "" (fixture "ex6-client") in
    strs (origins src) [ "refine/violated assert" ]);
  reg "modules refine: an abstract measure is defined inside its module and uninterpreted for clients" (fun () ->
    let d = one (fixture "abstract") in
    Run.eq d.code "refine/violated";
    Run.eq (origin d) "assert";
    Run.eq d.primary.span.start.line 17);
  reg "modules refine: functor application checks the argument per val of the parameter sig" (fun () ->
    strs (origins (fixture "functor"))
      [ "refine/violated argument `Bad` of functor `Div`"; "refine/violated argument `Bad` of functor `Div`" ];
    (* the body assumes the parameter's vals: an unrefined parameter makes its division unproved *)
    let src = edit "  (val k : {v : int | (> v 0)})\n  (val f" "  (val k : int)\n  (val f" (fixture "functor") in
    strs (List.filter (fun c -> c = "refine/precondition precondition of argument 2 of /") (origins src)) [ "refine/precondition precondition of argument 2 of /" ]);
  reg "modules refine: a functor body is checked against its result sig; clients of the application see it" (fun () ->
    let src = edit "(sig (val d : (-> (n : {n : int | (>= n 0)}) int)))" "(sig (val d : (-> (n : {n : int | (>= n 0)}) nat)))" (fixture "functor") in
    let src = "(type nat {v : int | (<= 0 v)})\n" ^ src in
    Run.eq (List.mem "refine/violated signature of `Div.d`" (origins src)) true;
    let src = edit "(module D2 (Div Bad))" "(fn use ((u : unit)) : int (D1.d -1))" (fixture "functor") in
    strs (origins src) [ "refine/precondition precondition of argument 1 of D1.d" ])

(* the checker reads Infer's resolution of names; invariants are
   refinements of their type, proved deeply or rejected. *)
let init_open_invariants () =
  reg "modules refine: an open shadows an earlier root definition (Infer's resolution, not spelling)" (fun () ->
    strs (origins (fixture "open-shadow")) [ "refine/postcondition postcondition of `g`" ];
    strs (origins (fixture "open-shadow-plain")) [ "refine/postcondition postcondition of `g`" ];
    (* and a definition after the open shadows the open *)
    strs (codes "(module M (fn f ((x : int)) : int -5))\n(open M)\n(fn f ((x : int)) : {r : int | (> r 0)} 1)\n(fn g ((x : int)) : {r : int | (> r 0)} (f x))") [];
    (* Example 6's client reaches Conn through its open *)
    strs (codes (fixture "ex6")) []);
  reg "modules refine: a measure arm may call an opened module's measure unqualified" (fun () ->
    strs (codes (fixture "open-measure")) []);
  reg "modules refine: an invariant is proved inside a shown val's result (option)" (fun () ->
    let d = one (fixture "inv-nested") in
    Run.eq d.code "refine/violated";
    Run.eq (origin d) "invariant on `t`";
    strs (codes (fixture "inv-ok-option")) []);
  reg "modules refine: an invariant inside a tuple result, both ways" (fun () ->
    strs (codes (fixture "inv-ok-tuple")) [];
    strs (origins (fixture "inv-bad-tuple")) [ "refine/violated invariant on `t`" ]);
  reg "modules refine: the invariant's type where no proof reaches is refine/unsupported on the sig val" (fun () ->
    let unsupported f = List.filter (fun (d : Diag.t) -> d.code = "refine/unsupported") (Testlib.refine_diags (fixture f)) in
    (match unsupported "inv-ref" with
    | [ d ] ->
        Run.eq d.message "invariant type `t` occurs in a position the checker cannot prove (under a parameter of `ref` that is not covariant) in the type of `make`";
        Run.eq d.primary.span.start.line 7
    | ds -> failwith (Printf.sprintf "inv-ref: %d refine/unsupported" (List.length ds)));
    (match unsupported "inv-arrow" with
    | [ d ] -> Run.contains d.message "(under an arrow type) in the type of `app`"
    | ds -> failwith (Printf.sprintf "inv-arrow: %d refine/unsupported" (List.length ds)));
    (* a polymorphic instance of the invariant's type constructor *)
    let src =
      "(module P\n  (sig (type (h s)) (type o) (measure q ((c : (h o))) : int) (invariant ((c : (h o))) (<= 0 (q c)))\n    (val mk : (-> (u : unit) (h s))))\n  (type o (| O))\n  (type (h s) (record (n : int)))\n  (measure q ((c : (h s))) : int (match c ({n} n)))\n  (fn mk ((u : unit)) : (h s) {n -1}))"
    in
    strs (List.map (fun (d : Diag.t) -> d.message) (List.filter (fun (d : Diag.t) -> d.code = "refine/unsupported") (Testlib.refine_diags src)))
      [ "invariant type `(h o)` occurs in a position the checker cannot prove (a polymorphic instance `(h s)`) in the type of `mk`" ]);
  reg "modules refine: a non-arrow val with a literal body meets its sig val's refinement" (fun () ->
    strs (codes "(module W (sig (val k : {v : int | (> v 0)})) (val k : int 1))") [];
    strs (origins "(module W (sig (val k : {v : int | (> v 0)})) (val k : int -1))") [ "refine/violated signature of `W.k`" ])

(* a predicate name's resolution belongs to its expansion, and
   follows the macro definition-site rule program names follow. *)
let init_templates () =
  let fails_g name f =
    match Testlib.refine_diags (fixture f) with
    | [ d ] ->
        Run.eq d.code "refine/postcondition";
        Run.eq (origin d) (Printf.sprintf "postcondition of `%s`" name);
        Run.contains d.message "fails for x=-4"
    | ds -> failwith (Printf.sprintf "%s: [%s]" f (String.concat "; " (List.map (fun (d : Diag.t) -> d.message) ds)))
  in
  reg "modules refine: two expansions of one template keep their own resolution" (fun () ->
    fails_g "g2" "macro-two-modules";
    fails_g "g2" "macro-in-module";
    (* g1 at the root uses root k = 1 and proves; g2 after (open M) uses M.k = -5 *)
    fails_g "g2" "macro-open";
    strs (codes (fixture "macro-root")) []);
  reg "modules refine: a template's predicate names resolve at the macro's definition module" (fun () ->
    fails_g "g1" "macro-defsite";
    strs (codes (fixture "macro-defsite-ok")) []);
  reg "modules refine: no invariant check where the type is reported unsupported" (fun () ->
    strs (codes (fixture "inv-ref")) [ "refine/unsupported" ])

(* copies of one written macro argument share span, mark and path; each keeps the
   resolution of its own scope (resolution is recorded against the atom node). *)
let has_sub hay needle =
  let n = String.length needle and h = String.length hay in
  let rec go i = i + n <= h && (String.sub hay i n = needle || go (i + 1)) in
  go 0

let init_macro_scopes () =
  let fails f names =
    strs
      (List.map (fun (d : Diag.t) -> d.code ^ " " ^ origin d ^ (if has_sub d.message "fails for x=-4" then " x=-4" else "")) (Testlib.refine_diags (fixture f)))
      (List.map (fun n -> Printf.sprintf "refine/postcondition postcondition of `%s` x=-4" n) names)
  in
  reg "modules refine: a macro argument placed in two scopes resolves in each" (fun () ->
    (* root k = -5, the opened / inner module's k = 1: g1 (root scope) must fail *)
    fails "arg-twice-open-root" [ "g1" ];
    fails "arg-twice-module-root" [ "g1" ];
    (* root k = 1, the other scope's k = -5: g1 proves, g2 fails *)
    fails "arg-twice-open" [ "g2" ];
    fails "arg-twice-module" [ "g2" ];
    fails "arg-twice-open-swapped" [ "g1" ])

(* a copy Infer walked but recorded no resolution for (an unbound name) is never lent
   a sibling copy's resolution; each case reports exactly what its hand-expanded control does. *)
let init_sibling_copies () =
  let errs f = List.sort compare (List.map (fun (d : Diag.t) -> d.code ^ " " ^ d.message) (Testlib.refine_diags (fixture f))) in
  let same f expected =
    strs (errs (f ^ "-ctl")) expected;
    strs (errs f) expected
  in
  reg "modules refine: an unrecorded predicate name is never borrowed from a sibling copy" (fun () ->
    (* g2 before (val k : int -5) sees the root k = -5; only g1 after (open M) sees M.k = 1 *)
    same "arg-unrecorded-val" [ "refine/postcondition cannot show (> x 0) for the result of `g2`; fails for x=-4" ];
    (* no root k: g2's k is unbound, as in the hand-expanded control *)
    same "arg-unrecorded-unbound"
      [ "refine/bad-pred unbound binder `k`"; "refine/postcondition cannot show (> x 0) for the result of `g2`; fails for x=0" ])

(* a module measure is spelled unqualified where the unit's modules or opens have it and
   no other measure shares the name; elsewhere it stays qualified. *)
let init () =
  init ();
  reg "modules refine: measure names are spelled as the diagnostic's module would" (fun () ->
    let m name =
      Printf.sprintf
        "(module %s (sig (type t) (measure q ((x : t)) : int) (val mk : (-> (n : int) {x : t | (= (q x) n)})))\n\
        \  (type t (record (k : int))) (measure q ((x : t)) : int (match x ({k} k))) (fn mk ((n : int)) : {x : t | (= (q x) n)} {k n}))\n"
        name
    in
    let msg src = (one src).message in
    Run.contains (msg (m "M" ^ "(fn f ((n : int)) : int (let ((x (M.mk n))) (/ 1 (M.q x))))\n")) "cannot show (<> (M.q x) 0)";
    Run.contains (msg (m "M" ^ "(open M)\n(fn f ((n : int)) : int (let ((x (mk n))) (/ 1 (q x))))\n")) "cannot show (<> (q x) 0)";
    (* a second measure named q: the qualified name stays *)
    Run.contains (msg (m "M" ^ m "N" ^ "(open M)\n(fn f ((n : int)) : int (let ((x (mk n))) (/ 1 (q x))))\n")) "cannot show (<> (M.q x) 0)")
