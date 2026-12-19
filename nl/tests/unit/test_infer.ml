open Testlib

let init () =
  Run.register "infer: basics-let-chain is clean" (fun () ->
    Run.eq ~show:(String.concat ",") (codes (Run.read "examples/basics-let-chain.nl")) []);
  Run.register "infer: mismatch has expected/actual" (fun () ->
    match diags "(fn f ((n : int)) : (option int) n)" with
    | [d] -> Run.eq d.code "type/mismatch"; Run.eq d.expected (Some "(option int)"); Run.eq d.actual (Some "int");
             Run.eq (List.exists (fun f -> f.Nl.Diag.title = "wrap in Some") d.fixes) true
    | _ -> failwith "count");
  Run.register "infer: occurs and ambiguous" (fun () ->
    Run.eq (codes "(val f : (-> a a) (lambda (x) (x x)))") ["type/occurs"];
    Run.eq (codes "(val r : (ref (list a)) (ref []))") ["type/ambiguous"]);
  Run.register "infer: unbound once" (fun () ->
    Run.eq (codes "(fn f ((n : int)) : int (+ (g n) (g n)))") ["type/unbound"]);
  Run.register "infer: arity and neg" (fun () ->
    Run.eq (codes "(val x : int (- 1))") ["type/arity"]);
  Run.register "infer: not comparable" (fun () ->
    Run.eq (codes "(val b : bool (= (lambda (x) x) (lambda (y) y)))") ["type/not-comparable"]);
  Run.register "infer: missing field" (fun () ->
    Run.eq (codes "(type p (record (x : int) (y : int)))\n(val v : p {x 1})") ["type/missing-field"]);
  Run.register "infer: unknown type name" (fun () ->
    Run.eq (codes "(fn f ((n : integer)) : int 1)") ["type/unknown"]);
  Run.register "infer: let polymorphism" (fun () ->
    Run.eq (codes "(val v : (tuple int string) (let ((id (lambda (x) x))) (tuple (id 1) (id \"s\"))))") []);
  Run.register "infer: do needs unit" (fun () ->
    Run.eq (codes "(val v : int (do 1 2))") ["type/mismatch"]);
  (* a fn's own parameters are not call edges in Order.plan *)
  Run.register "infer: a parameter named like a later fn is not a call edge" (fun () ->
    Run.eq ~show:(String.concat ",")
      (codes "(fn f ((g : int)) : int g)\n(val v : int 1)\n(fn g ((x : int)) : int (+ x v))") [];
    match check "(fn t1 ((t1 : int)) : int t1)" with
    | [Nl.Tast.TFn [a]], [] ->
        Run.eq a.recursive false;
        Run.eq ~show:(String.concat ",")
          (List.map Nl.Diag.code (diags_all "(fn t1 ((t1 : int)) : int t1)")) []
    | _ -> failwith "shape");
  (* definition-site resolution of macro-internal values across module boundaries *)
  Run.register "infer: a macro-internal name across a module boundary" (fun () ->
    let src =
      "(module M\n  (fn helper ((x : int)) : int (* x 10))\n  (defmacro h2 :usage \"(h2 x)\" ((_ x) (helper x))))\n(fn use ((n : int)) : int (M.h2 n))"
    in
    Run.eq ~show:(String.concat ",") (codes src) []);
  let twice_src body =
    "(module M (sig (macro twice) (val n : int))\n  (fn helper ((x : int)) : int (* 2 x))\n  (val n : int 1)\n  (defmacro twice :usage \"(twice x)\" ((_ x) (helper (helper x)))))\n(fn use ((k : int)) : int " ^ body ^ ")"
  in
  (* the Var paths of every reference to [name] in the body of fn [use] *)
  let var_paths name tops =
    let rec go acc (e : Nl.Tast.expr) =
      match e.e with
      | Var { ml; path; _ } when ml = name -> path :: acc
      | App (f, args) -> List.fold_left go (go acc f) args
      | Let (bs, b) -> go (List.fold_left (fun acc (_, x) -> go acc x) acc bs) b
      | _ -> acc
    in
    List.concat_map
      (function Nl.Tast.TFn fs -> List.concat_map (fun (f : Nl.Tast.fn) -> if f.name = "use" then List.rev (go [] f.body) else []) fs | _ -> [])
      tops
  in
  Run.register "macros: a template's free value resolves in the defining module even when hidden by its sig" (fun () ->
    let tops, cs = check (twice_src "(M.twice 3)") in
    Run.eq ~show:(String.concat ",") cs [];
    Run.eq (var_paths "helper" tops) [ [ "M" ]; [ "M" ] ];
    (* a direct reference to the hidden value from outside stays rejected *)
    Run.eq ~show:(String.concat ",") (codes (twice_src "(M.helper 3)")) [ "type/unbound" ]);
  Run.register "macros: a use-site local named like the hidden helper does not capture it" (fun () ->
    let tops, cs = check (twice_src "(let ((helper 0)) (+ helper (M.twice 3)))") in
    Run.eq ~show:(String.concat ",") cs [];
    Run.eq (var_paths "helper" tops) [ []; [ "M" ]; [ "M" ] ]);
  (* a name the defining module does not bind resolves from its scope chain (enclosing
     modules, prelude), never the use site *)
  Run.register "macros: a use-site top-level fn named like a prelude name in a template does not capture it" (fun () ->
    (* templates may use operators unqualified; neg is one, and a user may define a fn neg *)
    let src =
      "(module M (sig (macro negate))\n  (defmacro negate :usage \"(negate x)\" ((_ x) (neg x))))\n(fn neg ((x : int)) : string \"u\")\n(fn use ((k : int)) : int (M.negate k))"
    in
    let tops, cs = check src in
    Run.eq ~show:(String.concat ",") cs [];
    let rec find (e : Nl.Tast.expr) =
      match e.e with
      | Var { ml = "neg"; path; pure; _ } -> Some (path, pure, Nl.Ty.to_string e.ty)
      | App (f, args) -> List.find_map find (f :: args)
      | _ -> None
    in
    let hit =
      List.find_map
        (function Nl.Tast.TFn fs -> List.find_map (fun (f : Nl.Tast.fn) -> if f.name = "use" then find f.body else None) fs | _ -> None)
        tops
    in
    (* the prelude's neg: int -> int, pure; the user's returns string *)
    Run.eq hit (Some ([], true, "(-> int int)")));
  Run.register "macros: a template name its defining module cannot see is unbound at the use site" (fun () ->
    (* other is only a macro in M, so M binds no value other; the use site's val other must not capture it *)
    let src =
      "(module M (sig (macro m))\n  (defmacro other :usage \"(other x)\" ((_ x) x))\n  (defmacro m :usage \"(m x)\" ((_ x) (+ x other))))\n(val other : int 5)\n(fn use ((k : int)) : int (M.m k))"
    in
    match diags src with
    | [ d ] -> Run.eq ~show:Fun.id d.code "type/unbound"; Run.eq ~show:Fun.id d.message "unbound name other"
    | ds -> failwith (Printf.sprintf "%d diags" (List.length ds)));
  Run.register "modules: a module's own name is unbound inside its body" (fun () ->
    let msg src = match diags src with [ d ] -> Run.eq ~show:Fun.id d.code "type/unbound"; d.message | ds -> failwith (Printf.sprintf "%d diags" (List.length ds)) in
    Run.eq ~show:Fun.id
      (msg "(module M (sig (val f : (-> int int)) (val g : (-> int int)))\n  (fn f ((x : int)) : int x)\n  (fn g ((x : int)) : int (M.f x)))")
      "`M` is not in scope inside its own body; write `f`";
    Run.eq ~show:Fun.id
      (msg "(module Outer (val x : int 1) (module Inner (fn f ((n : int)) : int (+ n Inner.y)) (val y : int 2)))")
      "`Inner` is not in scope inside its own body; write `y`";
    Run.eq ~show:Fun.id
      (msg "(module Outer (val x : int 1) (module Inner (val y : int Outer.x)))")
      "`Outer` is not in scope inside its own body; write `x`";
    Run.eq ~show:Fun.id
      (msg "(module M (type t (| A B)) (fn f ((x : M.t)) : int 1))")
      "`M` is not in scope inside its own body; write `t`";
    Run.eq ~show:Fun.id
      (msg "(module M (type t (| A B)) (val a : t M.A))")
      "`M` is not in scope inside its own body; write `A`");
  Run.register "modules: qualified names outside the module or of earlier modules still check" (fun () ->
    Run.eq ~show:(String.concat ",")
      (codes "(module M (fn f ((x : int)) : int x))\n(fn g ((x : int)) : int (M.f x))\n(module N (fn h ((x : int)) : int (M.f x)))")
      []);
  Run.register "infer: mutual recursion groups" (fun () ->
    match fst (check "(fn even? ((n : int)) : bool (partial \"t\") (if (= n 0) true (odd? (- n 1))))\n(fn odd? ((n : int)) : bool (partial \"t\") (if (= n 0) false (even? (- n 1))))") with
    | [Nl.Tast.TFn [a; b]] -> Run.eq (a.recursive, b.recursive) (true, true)
    | _ -> failwith "groups");
  Run.register "infer: a self call inside an assert or a requires makes the fn recursive" (fun () ->
    List.iter
      (fun src -> match fst (check src) with [ Nl.Tast.TFn [ f ] ] -> Run.eq f.recursive true | _ -> failwith "group")
      [ "(fn f ((n : int)) : int (partial \"t\") (do (assert (> (f n) 0)) n))"; "(fn f ((n : int)) : int (decreases n) (requires (> (f n) 0)) n)" ])

let one src = match diags src with [ d ] -> d | ds -> failwith (Printf.sprintf "expected 1 diagnostic, got %d" (List.length ds))

let init () =
  init ();
  Run.register "infer: value restriction keeps let-bound ref monomorphic" (fun () ->
    Run.eq (codes "(val v : int (let ((r (ref []))) (do (set! r [1]) (set! r [\"s\"]) 1)))") ["type/mismatch"];
    Run.eq (codes "(val v : int (let ((r (ref []))) (do (set! r [1]) (set! r [2]) 1)))") []);
  Run.register "infer: or-pattern binds the same names" (fun () ->
    Run.eq (codes "(val v : int (match (tuple 1 2) ((or (tuple x 1) (tuple 1 x)) x) (_ 0)))") [];
    Run.eq (codes "(val v : int (match (tuple 1 \"s\") ((or (tuple x _) (tuple _ x)) 0) (_ 0)))") ["type/mismatch"];
    Run.eq (codes "(val v : int (match (tuple 1 2) ((or (tuple x 1) (tuple 1 y)) 0) (_ 0)))") ["type/mismatch"]);
  Run.register "infer: record update" (fun () ->
    let ty = "(type p (record (x : int) (mutable y : int)))\n" in
    Run.eq (codes (ty ^ "(fn h ((r : p)) : p {r with y 3})")) [];
    Run.eq (codes (ty ^ "(fn h ((r : p)) : p {r with y \"s\"})")) ["type/mismatch"];
    Run.eq (codes (ty ^ "(fn h ((r : p)) : p {r with z 3})")) ["type/missing-field"]);
  Run.register "infer: set! on mutable vs immutable field" (fun () ->
    let ty = "(type p (record (x : int) (mutable y : int)))\n" in
    Run.eq (codes (ty ^ "(fn g ((r : p)) : unit (set! (. r y) 2))")) [];
    let d = one (ty ^ "(fn f ((r : p)) : unit (set! (. r x) 2))") in
    Run.eq d.code "type/mismatch";
    Run.eq d.message "field x is not mutable");
  Run.register "infer: (- a) fix is (neg a), machine-applicable" (fun () ->
    let d = one "(fn f ((a : int)) : int (- a))" in
    Run.eq d.code "type/arity";
    match d.fixes with
    | [ { applicability = Machine; edits = [ Replace { replace; path; _ } ]; _ } ] ->
        Run.eq replace "(neg a)"; Run.eq path [0; 5]
    | _ -> failwith "fix");
  Run.register "infer: nested application arity" (fun () ->
    let d = one "(fn f ((a : int)) : int (+ (+ a 1 2) 3))" in
    Run.eq d.code "type/arity";
    Run.eq d.message "+ takes 2 arguments, 3 given";
    Run.eq d.primary.path [0; 5; 1];
    Run.eq (codes "(fn g ((x : int)) : int x)\n(fn f ((a : int)) : int (g (g a a)))") ["type/arity"]);
  Run.register "infer: and/or are n-ary" (fun () ->
    Run.eq (codes "(val b : bool (and true false true))") [];
    Run.eq (codes "(val b : bool (or false false (= 1 1) true))") [];
    Run.eq (codes "(val b : bool (and true))") ["type/arity"];
    Run.eq (codes "(val b : bool (and true 1 false))") ["type/mismatch"]);
  Run.register "infer: wrap in Some fix text and env" (fun () ->
    let d = one "(fn f ((n : int)) : (option int) (+ n 1))" in
    (match d.fixes with
     | [ { edits = [ Replace { replace; _ } ]; _ } ] -> Run.eq replace "(Some (+ n 1))"
     | _ -> failwith "fix");
    Run.eq (List.map (fun (n, t, _, _, _) -> (n, t)) d.env) [ ("n", "int") ]);
  Run.register "infer: comparison restrictions" (fun () ->
    Run.eq (codes "(val b : bool (= (ref 1) (ref 1)))") ["type/not-comparable"];
    Run.eq (codes "(type c (record (mutable n : int)))\n(val b : bool (< {n 1} {n 2}))") ["type/not-comparable"];
    Run.eq (codes "(type c (| (F (-> int int))))\n(fn f ((x : c)) : bool (= x x))") ["type/not-comparable"];
    Run.eq (codes "(val b : bool (= [1.0] [2.0]))") []);
  (* Regex.t and Regex.match are not comparable, as the Sql handle types are not *)
  Run.register "infer: Regex.t and Regex.match are not comparable" (fun () ->
    let d = one "(fn f ((a : Regex.t) (b : Regex.t)) : bool (= a b))" in
    Run.eq d.code "type/not-comparable";
    Run.eq ~show:Fun.id d.message "= cannot compare values of type Regex.t: it contains the Regex type Regex.t";
    (match d.fixes with
     | [ f ] -> Run.eq ~show:Fun.id f.title "compare the matched text (Regex.matched), not compiled patterns or matches"
     | _ -> failwith "fixes");
    let d = one "(fn g ((a : (option Regex.match))) : bool (= a None))" in
    Run.eq ~show:Fun.id d.message
      "= cannot compare values of type (option Regex.match): it contains the Regex type Regex.match";
    Run.eq (codes "(fn h ((a : Regex.t) (b : Regex.t)) : int (compare a b))") [ "type/not-comparable" ];
    (* Regex.piece through its Delim constructor; Regex.flag is comparable *)
    let d = one "(fn k ((a : Regex.piece)) : bool (= a a))" in
    Run.eq d.code "type/not-comparable";
    Run.eq ~show:Fun.id d.message "= cannot compare values of type Regex.piece: it contains the Regex type Regex.match";
    Run.eq (codes "(fn c ((a : Regex.flag) (b : Regex.flag)) : bool (= a b))") []);
  (* the five Https types are not comparable; Https.error is *)
  Run.register "infer: Https.origin, request, response, client and trust are not comparable" (fun () ->
    List.iter
      (fun n ->
        let d = one (Printf.sprintf "(fn f ((a : Https.%s) (b : Https.%s)) : bool (= a b))" n n) in
        Run.eq d.code "type/not-comparable";
        Run.eq ~show:Fun.id d.message (Printf.sprintf "= cannot compare values of type Https.%s: it contains the Https type Https.%s" n n);
        match d.fixes with
        | [ f ] -> Run.eq ~show:Fun.id f.title "compare Https.host-of, Https.status-of, Https.Test.request-line or the decoded body, not the values themselves"
        | _ -> failwith "fixes")
      [ "origin"; "request"; "response"; "client"; "trust" ];
    Run.eq (codes "(fn g ((a : (option Https.origin))) : bool (= a None))") [ "type/not-comparable" ];
    (* Yojson.Basic.t is not comparable either (a NaN float), with its own hint *)
    let d = one "(fn j ((a : Yojson.Basic.t) (b : Yojson.Basic.t)) : bool (= a b))" in
    Run.eq d.code "type/not-comparable";
    Run.eq ~show:Fun.id d.message "= cannot compare values of type Yojson.Basic.t: it contains the JSON type Yojson.Basic.t";
    (match d.fixes with [ f ] -> Run.eq ~show:Fun.id f.title "compare Yojson.Basic.to-string or use Yojson.Basic.equal?" | _ -> failwith "fixes");
    Run.eq (codes "(fn c ((a : Https.error) (b : Https.error)) : bool (= a b))") []);
  Run.register "infer: annotation variables are rigid" (fun () ->
    Run.eq (codes "(fn f ((x : a)) : a 1)") ["type/mismatch"];
    Run.eq (codes "(fn f ((x : a) (y : b)) : a y)") ["type/mismatch"];
    Run.eq (codes "(fn f ((x : a)) : a x)\n(val n : int (f 1))\n(val s : string (f \"s\"))") []);
  Run.register "infer: todo is a warning only" (fun () ->
    Run.eq (codes "(val r : int (todo \"later\"))") [];
    Run.eq (List.map Nl.Diag.code (diags_all "(val r : int (todo \"later\"))")) ["total/todo"]);
  Run.register "infer: unbound suggestions" (fun () ->
    let d = one "(fn f ((count : int)) : int (+ cuont 1))" in
    Run.eq d.code "type/unbound";
    Run.eq (List.map (fun (f : Nl.Diag.fix) -> f.title) d.fixes) ["use count"]);
  Run.register "infer: shape and basics-accumulate are clean" (fun () ->
    Run.eq (codes (Run.read "examples/shape.nl")) [];
    Run.eq (codes (Run.read "examples/basics-accumulate.nl")) [];
    Run.eq (codes (Run.read "examples/macros.nl")) ["expand/prelude-shadowed"; "expand/prelude-shadowed"])
let init () =
  init ();
  Run.register "infer: lambda against an incompatible arrow reports once" (fun () ->
    Run.eq (codes "(val f : (-> (tuple a int) int) (lambda ((x : (tuple string string))) 1))") ["type/mismatch"])

let groups tops = List.map (function Nl.Tast.TFn fs -> List.map (fun (f : Nl.Tast.fn) -> f.name) fs | _ -> []) tops

let init () =
  init ();
  Run.register "order: forward reference from a val to a later fn is rejected" (fun () ->
    let d = one "(val ha : int (hf 1))\n(type t (| A B))\n(fn hf ((x : int)) : int (match A (A x) (B 0)))" in
    Run.eq d.code "type/unbound";
    Run.eq d.message "`hf` is declared later in this file; move its definition above `ha`");
  Run.register "order: a fn group may not use a later type" (fun () ->
    let d = one "(fn hf ((x : int)) : int (match A (A x) (B 0)))\n(type t (| A B))" in
    Run.eq d.message "`A` is declared later in this file; move its definition above `hf`";
    let d = one "(fn hf ((x : u)) : int 1)\n(type u (| A B))" in
    Run.eq d.message "`u` is declared later in this file; move its definition above `hf`";
    let d = one "(fn hf ((x : shape)) : int 1)\n(type shape (| A B))" in
    Run.eq d.message "`shape` is declared later in this file; move its definition above `hf`");
  Run.register "order: a hoisted callee may not use a val after the caller" (fun () ->
    let d = one "(fn a ((x : int)) : int (b x))\n(val v : int 1)\n(fn b ((x : int)) : int (+ x v))" in
    Run.eq d.message "`v` is declared later in this file; move its definition above `a`");
  Run.register "order: type above, fn group below, val after" (fun () ->
    let tops, cs = check "(type t (| A B))\n(fn f ((x : t)) : int (partial \"t\") (g x))\n(fn g ((x : t)) : int (partial \"t\") (match x (A 1) (B (f A))))\n(val v : int (f B))" in
    Run.eq cs [];
    match tops with
    | [ TType _; TFn [ f; g ]; TVal _ ] -> Run.eq (f.name, g.name, f.recursive, g.recursive) ("f", "g", true, true)
    | _ -> failwith "order");
  Run.register "order: fn -> fn forward reference places the callee first" (fun () ->
    let tops, cs = check "(fn f ((x : int)) : int (g x))\n(fn g ((x : int)) : int x)" in
    Run.eq cs [];
    Run.eq (groups tops) [ [ "g" ]; [ "f" ] ]);
  Run.register "order: fn forward reference across an open is rejected with the open message" (fun () ->
    let d = one "(module S (fn get ((x : string)) : int (String.length x)))\n(fn use ((x : string)) : int (late x))\n(open S)\n(fn late ((x : string)) : int (get x))" in
    Run.eq d.code "type/unbound";
    Run.eq d.message "`late` is declared after an (open) that follows this use; move the open above `use` or define `late` before it";
    Run.eq (codes "(module S (fn get ((x : string)) : int (String.length x)))\n(open S)\n(fn use ((x : string)) : int (late x))\n(fn late ((x : string)) : int (get x))") []);
  Run.register "order: fn forward reference within a segment still hoists" (fun () ->
    let tops, cs = check "(fn a ((x : int)) : int x)\n(open List)\n(fn c ((x : int)) : int (d x))\n(fn d ((x : int)) : int x)" in
    Run.eq cs [];
    Run.eq (groups tops) [ [ "a" ]; []; [ "d" ]; [ "c" ] ]);
  Run.register "order: group indices are unique across nested modules" (fun () ->
    match fst (check "(fn a ((x : int)) : int x)\n(module M (fn b ((x : int)) : int x))\n(fn c ((x : int)) : int x)") with
    | [ TFn [ a ]; TModule { body = [ TFn [ b ] ]; _ }; TFn [ c ] ] -> Run.eq (a.group, b.group, c.group) (0, 1, 2)
    | _ -> failwith "shape");
  Run.register "order: a macro-introduced local does not hide a call to a top-level fn" (fun () ->
    let src =
      "(defmacro twice :usage \"(twice e)\" ((_ e) (let ((f (lambda (x) x))) (f e))))\n"
      ^ "(fn g ((n : int)) : int (partial \"t\") (twice (f n)))\n(fn f ((n : int)) : int (partial \"t\") (g n))"
    in
    let tops, cs = check src in
    Run.eq cs [];
    match tops with [ TFn [ g; f ] ] -> Run.eq (g.recursive, f.recursive) (true, true) | _ -> failwith "groups");
  Run.register "infer: comparison on a function found after the comparison" (fun () ->
    Run.eq (codes "(val cmp : bool ((lambda (x) (= x x)) (lambda (y) y)))") ["type/not-comparable"];
    (* a known limitation: the variable of a generalised let is accepted *)
    Run.eq (codes "(val ok : bool (let ((eq (lambda (x) (= x x)))) (eq 1)))") []);
  Run.register "infer: one field typo, one diagnostic" (fun () ->
    let ty = "(type p (record (x : int) (y : int)))\n" in
    let d = one (ty ^ "(val v : p {x 1 z 2})") in
    Run.eq d.code "type/missing-field";
    Run.eq d.message "no field z in type p; it lacks field y";
    (match d.fixes with
     | [ { applicability = Maybe; edits = [ Replace { replace; path; _ } ]; _ } ] -> Run.eq (replace, path) ("y", [ 1; 4; 2 ])
     | _ -> failwith "fix");
    Run.eq (codes (ty ^ "(val v : p {z 1 x 2 w 3})")) ["type/missing-field"];
    Run.eq (codes (ty ^ "(fn f ((r : p)) : p {r with z 3 w 4})")) ["type/missing-field"];
    Run.eq (codes (ty ^ "(fn f ((r : p)) : int (match r ({x z w} x)))")) ["type/missing-field"]);
  Run.register "infer: patterns: partial record, cons on tuples" (fun () ->
    Run.eq (codes "(type p (record (x : int) (y : int)))\n(fn f ((r : p)) : int (match r ({x} x)))") [];
    Run.eq (codes "(fn f ((l : (list (tuple int string)))) : int (match l ((:: (tuple n _) _) n) ([] 0)))") []);
  Run.register "infer: annotation var instantiated by the body" (fun () ->
    let d = one "(fn f ((x : a)) : int x)" in
    Run.eq (d.code, d.expected, d.actual) ("type/mismatch", Some "a", Some "int"));
  Run.register "infer: duplicate type in one module" (fun () ->
    Run.eq (codes "(type t (| A))\n(type t (| B))") ["parse/duplicate-binder"])

(* a mismatch at a tail of a fn body points at the declared return type (10 §6). *)
let init () =
  init ();
  Run.register "infer: return-type mismatch names the annotation" (fun () ->
    let d = one "(fn f ((b : bool)) : (option int) (if b 1 None))" in
    (match d.secondary with
    | [ (si, l) ] -> Run.eq l "return type (option int) declared here"; Run.eq si.path [ 0; 4 ]
    | _ -> failwith "secondary");
    Run.eq d.see [ "type/ambiguous" ];
    Run.eq (one "(fn f ((x : int)) : int (+ x \"a\"))").secondary [])

(* OCaml/C equality spellings suggest the nl operator, not the nearest name. *)
let init () =
  init ();
  Run.register "infer: == suggests =, != suggests <>" (fun () ->
    let title src = match (one src).fixes with [ f ] -> f.title | _ -> failwith "fixes" in
    Run.eq (title "(val b : bool (== 1 1))") "use =";
    Run.eq (title "(val b : bool (!= 1 1))") "use <>")

let () =
  Run.register "prelude: .nli constructors are not in the unqualified scope" (fun () ->
    Run.eq (Testlib.codes "(val x : Sexp.t (Atom \"a\"))") ["type/unbound"];
    Run.eq (Testlib.codes "(val x : Sexp.t (Sexp.Atom \"a\"))") [])

let () =
  Run.register "derive: a module whose sig derives show must provide pp-/show-" (fun () ->
    let ds = Testlib.diags "(module M (sig (type t (derive show))) (type t int))" in
    Run.eq ~show:(String.concat ",") (List.sort_uniq compare (List.map Nl.Diag.code ds)) [ "type/missing-item" ];
    Run.contains (String.concat "\n" (List.map (fun (d : Nl.Diag.t) -> d.message) ds)) "pp-t";
    Run.eq ~show:(String.concat ",") (Testlib.codes "(module M (sig (type t (derive show))) (type t int (derive show)))") [])

let () =
  Run.register "derive: sig item paths do not shift after derived vals" (fun () ->
    let ds = Testlib.diags "(module M (sig (type t (derive show)) (val a : t)) (type t int))" in
    let declared (d : Nl.Diag.t) = List.map (fun ((si : Nl.Diag.span_info), _) -> si.path) d.secondary in
    let by n = List.find (fun (d : Nl.Diag.t) -> Nl.Diag.(String.length d.message > 0) && (try ignore (Str.search_forward (Str.regexp_string ("val " ^ n ^ ",")) d.message 0); true with Not_found -> false)) ds in
    Run.eq ~show:(String.concat ",") (List.map Nl.Diag.code ds) [ "type/missing-item"; "type/missing-item"; "type/missing-item" ];
    Run.eq (declared (by "pp-t")) [ [ 0; 2; 1 ] ];
    Run.eq (declared (by "show-t")) [ [ 0; 2; 1 ] ];
    Run.eq (declared (by "a")) [ [ 0; 2; 2 ] ])

let init_printer () =
  let src d = Printf.sprintf "(type pt (record (x : int)) (derive %s))\n(property \"p\" ((v (Gen.list gen-pt))) (= v v))" d in
  Run.register "codes: test/no-printer on a property over a type without printers" (fun () ->
    Run.eq (Testlib.codes (src "gen")) [ "test/no-printer" ];
    let d = List.hd (Testlib.diags (src "gen")) in
    Run.contains d.Nl.Diag.message "property argument v : (list pt) has no printer";
    Run.eq (Testlib.codes (src "gen sexp")) []);
  Run.register "codes: phase order puts regex between route and ui" (fun () ->
    let r = Nl.Codes.phase_rank in
    Run.eq (r "route/bad-pattern" < r "regex/bad-pattern" && r "regex/non-literal" < r "ui/tag-name") true);
  Run.register "codes: phase order puts https between regex and ui" (fun () ->
    let r = Nl.Codes.phase_rank in
    Run.eq (r "regex/non-literal" < r "https/bad-origin" && r "https/owned-header" < r "ui/tag-name") true;
    Run.eq ~show:(String.concat " ") Nl.Codes.phase_names
      [ "parse"; "expand"; "type"; "once"; "sql"; "route"; "regex"; "https"; "ui"; "error"; "refine"; "send"; "total"; "test"; "emit"; "build"; "lint"; "internal" ]);
  Run.register "codes: phase order puts test between total and emit" (fun () ->
    let r = Nl.Codes.phase_rank in
    Run.eq (r "total/todo" < r "test/no-printer" && r "test/no-printer" < r "emit/unsupported") true)

let () =
  Run.register "infer: test-io body must have type (-> Eio.env bool)" (fun () ->
    Run.eq (Testlib.codes "(test-io \"t\" (lambda ((env : Eio.env)) 1))") [ "type/mismatch" ];
    Run.eq (Testlib.codes "(test-io \"t\" (lambda ((env : Eio.env)) true))") [])

let () =
  Run.register "strict: main may use Eio capabilities; print_endline is unbound" (fun () ->
    let main body = "(fn main ((env : Eio.env)) : unit " ^ body ^ ")" in
    Run.eq ~show:(String.concat ",")
      (Testlib.codes ~strict:true
         (main
            "(Eio.Switch.run (lambda ((sw : Eio.sw)) (match (Eio.Net.accept sw (Eio.Net.listen sw (Eio.Stdenv.net env) \"127.0.0.1\" 8099)) ((tuple f _) (Eio.Flow.write f (Instant.to-string (Eio.Clock.now (Eio.Stdenv.clock env))))))))"))
      [];
    Run.eq ~show:(String.concat ",") (Testlib.codes ~strict:true (main "(print_endline \"x\")")) [ "type/unbound" ]);
  (* exit through the env capability is strict-clean *)
  Run.register "strict: Eio.Stdenv.exit is a capability call, clean under strict" (fun () ->
    Run.eq ~show:(String.concat ",")
      (Testlib.codes ~strict:true "(fn main ((env : Eio.env)) : unit (Eio.Stdenv.exit env 1))")
      [])

let () =
  Run.register "import: .nli module is qualified-only; ambient reported only under strict" (fun () ->
    let dir = Filename.concat (Filename.get_temp_dir_name ()) (Printf.sprintf "nl-import-%d" (Unix.getpid ())) in
    (try Unix.mkdir dir 0o755 with Unix.Unix_error _ -> ());
    let write f s = Out_channel.with_open_bin (Filename.concat dir f) (fun oc -> output_string oc s) in
    write "sys.nli" "(val getenv? : (-> string (option string)) (shim \"Sys.getenv_opt\") (effect ambient))\n(val pid : (-> unit int))\n";
    let codes ?strict src =
      List.map Nl.Diag.code (snd (Testlib.run ?strict ~file:(Filename.concat dir "t.nl") src))
    in
    let imp = "(import Sys (ocaml \"sys.nli\"))\n" in
    let use = imp ^ "(fn f () : (option string) (Sys.getenv? \"X\"))" in
    Run.eq ~show:(String.concat ",") (codes use) [];
    Run.eq ~show:(String.concat ",") (codes ~strict:true use) [ "type/ambient" ];
    Run.eq ~show:(String.concat ",") (codes ~strict:true (imp ^ "(fn f () : int (Sys.pid ()))")) [];
    Run.eq ~show:(String.concat ",") (codes ~strict:true (imp ^ "(fn f () : int (pid ()))")) [ "type/unbound" ];
    Run.eq ~show:(String.concat ",") (codes (imp ^ "(fn f () : int (Sys.pid ()))\n(import Sys)")) [ "parse/bad-form" ])

(* parallel and unsafe_sendable are Tast nodes *)
let () =
  let show = String.concat "," in
  Run.register "infer: parallel names are bound in the body only" (fun () ->
    Run.eq ~show (Testlib.codes "(fn f ((pool : Par.pool)) : int (parallel pool (a 1) (b a) (+ a b)))") [ "type/unbound" ]);
  Run.register "infer: the parallel pool is a Par.pool" (fun () ->
    Run.eq ~show (Testlib.codes "(fn f ((p : int)) : int (parallel p (a 1) a))") [ "type/mismatch" ]);
  Run.register "infer: a repeated parallel name" (fun () ->
    Run.eq ~show (Testlib.codes "(fn f ((pool : Par.pool)) : int (parallel pool (a 1) (a 2) a))") [ "parse/duplicate-binder" ]);
  Run.register "infer: unsafe_sendable is a node of its operand's type" (fun () ->
    match Testlib.check "(fn f ((x : int)) : int (unsafe_sendable x \"r\"))" with
    | [ Nl.Tast.TFn [ f ] ], [] -> (
        match f.body.e with
        | Unsafe ({ ty; _ }, "r") -> Run.eq (Nl.Ty.to_string ty) "int"
        | _ -> failwith "not an Unsafe node")
    | _ -> failwith "shape")

(* imports named like prelude modules *)
let () =
  Run.register "infer: an import named like a prelude module" (fun () ->
    let dir = Filename.concat (Filename.get_temp_dir_name ()) (Printf.sprintf "nl-impprel-%d" (Unix.getpid ())) in
    (try Unix.mkdir dir 0o755 with Unix.Unix_error _ -> ());
    Out_channel.with_open_bin (Filename.concat dir "z.nli") (fun oc -> output_string oc "(val one : int)\n");
    Run.eq ~show:(String.concat ",")
      (List.map Nl.Diag.code (snd (Testlib.run ~file:(Filename.concat dir "t.nl") "(import List (ocaml \"z.nli\"))")))
      [ "parse/bad-form" ])

let fix_view (d : Nl.Diag.t) =
  List.map
    (fun (f : Nl.Diag.fix) ->
      (f.title, List.filter_map (function Nl.Diag.Replace r -> Some r.replace | _ -> None) f.edits))
    d.fixes

let init_spelling () =
  Run.register "infer: measures in requires, ensures, assert and assume" (fun () ->
    let none s = Run.eq ~show:(String.concat ",") (codes s) [] in
    none "(fn f ((a : (array int)) (i : int)) : int (requires (and (<= 0 i) (< i (alen a)))) 0)";
    none "(fn f ((l : (list int))) : int (ensures (= result (len l))) 0)";
    none "(fn f ((s : string)) : int (do (assert (>= (slen s) 0)) 0))";
    none "(fn f ((s : string)) : int (do (assume (>= (slen s) 0)) 0))";
    Run.eq ~show:(String.concat ",") (codes "(fn k ((l : (list int))) : int (len l))") [ "type/unbound" ]);
  Run.register "infer: a measure in requires does not open the body: len there is still unbound" (fun () ->
    Run.eq ~show:(String.concat ",") (codes "(fn f ((l : (list int))) : int (requires (> (len l) 0)) (len l))") [ "type/unbound" ]);
  Run.register "infer: a local len inside an assert predicate wins over the measure (no diagnostic)" (fun () ->
    Run.eq ~show:(String.concat ",") (codes "(fn f ((l : (list int))) : int (do (assert (let ((len 3)) (> len 0))) 0))") []);
  Run.register "infer: OCaml-spelling hints" (fun () ->
    let one src =
      match diags src with
      | [ d ] -> Run.eq d.code "type/unbound"; fix_view d
      | l -> failwith (Printf.sprintf "%s: %d diagnostics" src (List.length l))
    in
    let unary name ty = Printf.sprintf "(fn k ((x : %s)) : int (%s x))" ty name in
    let check src title repl = Run.eq ~show:(fun l -> String.concat ";" (List.map (fun (t, r) -> t ^ "=>" ^ String.concat "," r) l)) (one src) [ (title, repl) ] in
    List.iter
      (fun (n, ty, r) -> check (unary n ty) ("use " ^ r) [ r ])
      [ ("string_of_int", "int", "Int.to_string"); ("int_of_string", "string", "Int.of_string?");
        ("float_of_int", "int", "Float.of_int"); ("string_of_float", "float", "Float.to_string");
        ("List.hd", "(list int)", "List.hd?"); ("List.tl", "(list int)", "List.tl?");
        ("List.nth", "(list int)", "List.nth?"); ("List.find", "(list int)", "List.find?");
        ("List.assoc", "(list int)", "List.assoc?") ];
    List.iter
      (fun (n, ty, r) ->
        check (unary n ty) (Printf.sprintf "%s is a measure, valid in predicates only; in code use %s" n r) [ r ])
      [ ("len", "(list int)", "List.length"); ("alen", "(array int)", "Array.length"); ("slen", "string", "String.length") ];
    List.iter
      (fun n ->
        check (unary n "string") "ambient IO is not in the prelude; take an Eio.stdout capability (03 §8)" [])
      [ "print_endline"; "print_string"; "Printf.printf" ];
    match diags "(fn k ((l : (list int))) : int (lenght l))" with
    | [ d ] -> Run.eq ~show:(String.concat ";") (List.map fst (fix_view d)) [ "use Array.length"; "list Array's items with: nl sig Array" ] (* nearest breaks the three-way tie alphabetically, and the nl sig hint follows *)
    | _ -> failwith "lenght")

(* an example is typed exactly as a test and lowered to a TTest named
   [example Mod:L:C]; emitted as a test, dropped as one under melange *)
let init_examples () =
  Run.register "infer: an example types as a bool test named example Mod:L:C" (fun () ->
    let src = "(fn f ((x : int)) : int x)\n(example (= (f 1) 1))\n(module M\n  (example (= (List.length []) 0)))\n" in
    let tops, cs = check src in
    Run.eq ~show:(String.concat ",") cs [];
    let names =
      List.concat_map
        (function
          | Nl.Tast.TTest (n, _) -> [ n ]
          | Nl.Tast.TModule { body; _ } -> List.filter_map (function Nl.Tast.TTest (n, _) -> Some n | _ -> None) body
          | _ -> [])
        tops
    in
    Run.eq ~show:(String.concat ",") names [ "example Test:2:1"; "example Test:4:3" ]);
  Run.register "infer: a macro-produced example is named by its use site" (fun () ->
    let src =
      "(defmacro claim :usage \"(claim 1 1)\" ((_ a b) (example (= a b))))\n(claim 1 1)\n  (claim 2 2)\n(defmacro both :usage \"(both 1)\" ((_ a) (splice (example (= a a)) (example (= (+ a 0) a)))))\n(both 3)\n"
    in
    let a = Nl.Driver.analyse ~file:"t.nl" src in
    Run.eq ~show:(String.concat ",") (List.map Nl.Diag.code a.diags) [];
    let names = List.filter_map (function Nl.Tast.TTest (n, _) -> Some n | _ -> None) (Option.get a.tast).tops in
    Run.eq ~show:(String.concat ",") names [ "example T:2:1"; "example T:3:3"; "example T:5:1"; "example T:5:1.2" ]);
  Run.register "infer: a duplicate test name in one file is parse/bad-form" (fun () ->
    let one src =
      match List.filter (fun (d : Nl.Diag.t) -> d.code = "parse/bad-form") (Nl.Driver.analyse ~file:"t.nl" src).diags with
      | [ d ] -> (d.message, d.primary.span.start.line)
      | ds -> failwith (Printf.sprintf "expected one parse/bad-form, got %d" (List.length ds))
    in
    Run.eq (one "(test \"x\" (= 1 1))\n(test \"x\" (= 2 2))\n") ("duplicate test name: x", 2);
    Run.eq (one "(example (= 1 1))\n(test \"example T:1:1\" (= 2 2))\n") ("duplicate test name: example T:1:1", 2);
    Run.eq (one "(property \"p\" ((n Gen.small-int)) (= n n))\n(module M (test-io \"p\" (lambda ((env : Eio.env)) (= 1 1))))\n") ("duplicate test name: p", 2);
    Run.eq (List.map Nl.Diag.code (Nl.Driver.analyse ~file:"t.nl" "(test \"x\" (= 1 1))\n(test \"y\" (= 1 1))\n").diags) []);
  Run.register "infer: an example that is not a bool is type/mismatch, as a test" (fun () ->
    Run.eq ~show:(String.concat ",") (codes "(example 1)") (codes "(test \"t\" 1)");
    Run.eq ~show:(String.concat ",") (codes "(example 1)") [ "type/mismatch" ]);
  Run.register "infer: an example emits as a test; melange drops it" (fun () ->
    let f = tast_file ~name:"t" "(fn f ((x : int)) : int x)\n(example (= (f 1) 1))\n" in
    (match Nl.Emit_file.file ~target:Nl.Target.Ocaml f with
     | Ok o -> Run.contains o.ml {|"example T:2:1"|}
     | Error _ -> failwith "emit");
    match Nl.Emit_file.file ~target:Nl.Target.Melange f with
    | Ok o -> Run.eq (Str.string_match (Str.regexp ".*example T:2:1") (String.map (fun c -> if c = '\n' then ' ' else c) o.ml) 0) false
    | Error _ -> failwith "emit melange")

(* qualified record labels (. r M.f), {M.f e ..}, {r with M.f e},
   (set! (. r M.f) e) and {M.f} patterns resolve in module M; the shadowing diagnostics *)
let qm = "(module M (type t (record (name : string) (rank : int))))\n"
let qemit src = match Nl.Emit_file.file (Testlib.tast_file ~name:"t" src) with Ok o -> o.ml | Error ds -> failwith (Nl.Diag.code (List.hd ds))
let qshow = String.concat ","
let find_code code src = match List.find_opt (fun (d : Nl.Diag.t) -> d.code = code) (diags src) with Some d -> d | None -> failwith ("no " ^ code ^ " in " ^ qshow (codes src))

let init_qual () =
  Run.register "infer: a qualified field read (. x M.rank) resolves in M" (fun () ->
      Run.eq ~show:qshow (codes (qm ^ "(fn getl ((x : M.t)) : int (. x M.rank))")) []);
  Run.register "emit: a qualified field read emits x.M.rank" (fun () ->
      Run.contains (qemit (qm ^ "(fn getl ((x : M.t)) : int (. x M.rank))")) "x.M.rank");
  Run.register "infer: qualified construction and update" (fun () ->
      Run.eq ~show:qshow
        (codes (qm ^ "(fn mk ((d : string)) : M.t {M.name d M.rank 1})\n(fn up ((x : M.t)) : M.t {x with M.rank 2})")) [];
      (* one qualified label qualifies the rest *)
      Run.eq ~show:qshow (codes (qm ^ "(fn mk ((d : string)) : M.t {M.name d rank 1})")) []);
  Run.register "infer: a qualified label in a later position qualifies the construction" (fun () ->
      Run.eq ~show:qshow (codes (qm ^ "(fn mk ((d : string)) : M.t {name d M.rank 1})")) []);
  Run.register "infer: a qualified record pattern" (fun () ->
      Run.eq ~show:qshow (codes (qm ^ "(fn nm ((x : M.t)) : string (match x ({M.name} name)))")) []);
  Run.register "infer: a shadowed label: hint at the use, label-shadowed at the declaration" (fun () ->
      let src = qm ^ "(open M)\n(type q (record (name : string) (post : int)))\n(fn getm ((x : M.t)) : string (. x name))" in
      let d = find_code "type/mismatch" src in
      Run.contains d.message "shadows";
      Run.eq ~show:qshow (List.filter_map (fun (f : Nl.Diag.fix) -> if f.title = "write (. x M.name)" then Some f.title else None) d.fixes) [ "write (. x M.name)" ];
      let w = find_code "type/label-shadowed" src in
      Run.eq ~show:string_of_int w.primary.span.start.line 3);
  Run.register "infer: a field of another module not in scope" (fun () ->
      let d = find_code "type/missing-field" (qm ^ "(fn getl ((x : M.t)) : int (. x rank))") in
      Run.eq ~show:Fun.id d.message "`M.t`'s field `rank` is not in scope: write (. x M.rank) or (open M)");
  Run.register "infer: (. x M.nosuch) is missing-field naming M.t" (fun () ->
      let d = find_code "type/missing-field" (qm ^ "(fn g ((x : M.t)) : int (. x M.nosuch))") in
      Run.contains d.message "M.t");
  Run.register "infer: a sig-abstract M.t keeps the abstract message" (fun () ->
      let src f = "(module M (sig (type t)) (type t (record (name : string))))\n(fn g ((x : M.t)) : string (. x " ^ f ^ "))" in
      let d = find_code "type/unbound" (src "M.name") in
      Run.contains d.message "abstract");
  Run.register "emit: an import-shim module's field read emits through its OCaml path" (fun () ->
      let d = Testlib.temp_dir "nl-qual" "" in
      Out_channel.with_open_bin (Filename.concat d "item.nli") (fun oc -> output_string oc "(type t (record (name : string) (rank : int)))\n");
      let src = "(import Item (ocaml \"item.nli\"))\n(fn nm ((b : Item.t)) : string (. b Item.name))\n" in
      let f = match Testlib.run ~send:false ~file:(Filename.concat d "t.nl") src with Some f, _ -> f | None, ds -> failwith (qshow (List.map Nl.Diag.code ds)) in
      match Nl.Emit_file.file f with Ok o -> Run.contains o.ml "b.Item.name" | Error ds -> failwith (Nl.Diag.code (List.hd ds)));
  Run.register "infer: a later open that shadows a local label warns at the open" (fun () ->
      let src =
        "(type cmp (record (host : string) (rel : string)))\n(module Location (type location (record (host : string) (rel : string))))\n(open Location)\n"
      in
      let w = find_code "type/label-shadowed" src in
      Run.eq ~show:string_of_int w.primary.span.start.line 3);
  Run.register "infer: the shadow hint's text" (fun () ->
      let src = qm ^ "(open M)\n(type q (record (name : string) (post : int)))\n(fn getm ((x : M.t)) : string (. x name))" in
      let d = find_code "type/mismatch" src in
      Run.eq ~show:Fun.id d.message "`name` here is `q`'s field (line 3), which shadows `M.t`'s `name`")

let init_qual_codes () =
  Run.register "codes: type/label-shadowed is a type warning" (fun () ->
      match Nl.Codes.lookup "type/label-shadowed" with
      | Nl.Codes.Type, Nl.Codes.Warning, _ -> ()
      | _ -> failwith "type/label-shadowed")

let init_qual_examples () =
  Run.register "examples: two generated sql modules' rows read qualified in one scope, no open" (fun () ->
      let d = Testlib.temp_dir "nl-qual" "" in
      List.iter
        (fun n ->
          let src = Run.read ("nl/tests/unit/sql/gen/" ^ n) in
          Out_channel.with_open_bin (Filename.concat d n) (fun oc -> output_string oc src))
        [ "blogPosts.nli"; "blogTouch.nli" ];
      let src =
        "(import BlogPosts (ocaml \"blogPosts.nli\"))\n(import BlogTouch (ocaml \"blogTouch.nli\"))\n\
         (fn title ((r : BlogPosts.row)) : (option string) (. r BlogPosts.title))\n\
         (fn when ((r : BlogPosts.row)) : (option Instant.t) (. r BlogPosts.published-at))\n"
      in
      let f, ds = Testlib.run ~send:false ~file:(Filename.concat d "t.nl") src in
      Run.eq ~show:qshow (List.map Nl.Diag.code (List.filter Nl.Diag.is_error ds)) [];
      match Option.map Nl.Emit_file.file f with
      | Some (Ok o) -> Run.contains o.ml "r.BlogPosts.title"; Run.contains o.ml "r.BlogPosts.published_at"
      | Some (Error ds) -> failwith (Nl.Diag.code (List.hd ds))
      | None -> failwith "check")

let qshim_nli = "(type t (record (a : int) (b : int)) (shim \"Other.t\"))\n"

let qshim_emit body =
  let d = Testlib.temp_dir "nl-qshim" "" in
  Out_channel.with_open_bin (Filename.concat d "x.nli") (fun oc -> output_string oc qshim_nli);
  let src = "(import X (ocaml \"x.nli\"))\n" ^ body in
  match Testlib.run ~send:false ~file:(Filename.concat d "t.nl") src with
  | Some f, _ -> ( match Nl.Emit_file.file f with Ok o -> o.ml | Error ds -> failwith (Nl.Diag.code (List.hd ds)))
  | None, ds -> failwith (qshow (List.map Nl.Diag.code (List.filter Nl.Diag.is_error ds)))

let init_qual_more () =
  Run.register "infer: a qualified pattern binds the bare name (no false edge to a later fn)" (fun () ->
      Run.eq ~show:qshow
        (codes
           "(module M (type t (record (name : string))))\n\
            (fn get ((x : M.t)) : string (match x ({M.name} name)))\n\
            (val k : int 1)\n\
            (fn name ((n : int)) : int (+ n k))")
        []);
  Run.register "infer: duplicate labels compare unqualified names" (fun () ->
      List.iter
        (fun p -> Run.eq ~show:qshow (codes (qm ^ "(fn f ((x : M.t)) : int (match x (" ^ p ^ " 0)))")) [ "parse/duplicate-binder" ])
        [ "{M.name name}"; "{name M.name}"; "{M.name N.name}" ];
      let d = find_code "type/missing-field" (qm ^ "(fn mk ((d : string)) : M.t {M.name d name d M.rank 1})") in
      Run.contains d.message "listed twice";
      let d = find_code "type/missing-field" (qm ^ "(fn up ((x : M.t)) : M.t {x with M.rank 1 rank 2})") in
      Run.contains d.message "listed twice");
  Run.register "infer: mixed qualifiers in one listing" (fun () ->
      let qn = qm ^ "(module N (type u (record (z : int))))\n" in
      ignore (find_code "type/mixed-qualifier" (qn ^ "(fn mk ((d : string)) : M.t {M.name d N.rank 1})"));
      ignore (find_code "type/mixed-qualifier" (qn ^ "(fn f ((x : M.t)) : string (match x ({M.name N.rank} name)))"));
      ignore (find_code "type/mixed-qualifier" (qn ^ "(fn up ((x : M.t)) : M.t {x with M.rank 1 N.name \"a\"})")));
  Run.register "emit: a shimmed record's qualified read, pattern, construction and update" (fun () ->
      let ml = qshim_emit "(fn ra ((r : X.t)) : int (. r X.a))\n(fn pa ((r : X.t)) : int (match r ({X.a} a)))\n(fn mk ((n : int)) : X.t {X.a n X.b 2})\n(fn up ((r : X.t)) : X.t {r with X.b 3})\n" in
      List.iter (Run.contains ml) [ "r.Other.a"; "{ Other.a; _ }"; "Other.a = n"; "Other.b = 3" ]);
  Run.register "emit: a qualified read under melange" (fun () ->
      let f = Testlib.tast_file ~name:"t" (qm ^ "(fn getl ((x : M.t)) : int (. x M.rank))") in
      match Nl.Emit_file.file ~target:Nl.Target.Melange f with
      | Ok o -> Run.contains o.ml "x.M.rank"
      | Error ds -> failwith (Nl.Diag.code (List.hd ds)));
  Run.register "refine: a qualified field in a refinement and in a measure body" (fun () ->
      Run.eq ~show:qshow
        (codes
           "(module M (type t (record (n : int))))\n\
            (fn getn ((x : M.t)) : {v : int | (= v (. x M.n))} (. x M.n))\n\
            (measure mn ((x : M.t)) : int (match x ({M.n} n)))\n\
            (fn g ((x : M.t)) : {v : int | (= v (mn x))} (. x M.n))")
        [])

let init_qual_more_codes () =
  Run.register "codes: type/mixed-qualifier is a type error" (fun () ->
      match Nl.Codes.lookup "type/mixed-qualifier" with Nl.Codes.Type, Nl.Codes.Error, _ -> () | _ -> failwith "type/mixed-qualifier")

(* an inline-constructor record pattern's qualifier *)
let init_qual_inline () =
  let m = "(module M (type o (| (Out (record (n : int))) Empty)))\n(module N (type u (record (n : int))))\n" in
  let f p = m ^ "(fn g ((x : M.o)) : int (match x (" ^ p ^ " n) (_ 0)))" in
  Run.register "infer: an inline constructor's record pattern takes the constructor's module" (fun () ->
      Run.eq ~show:qshow (codes (f "(M.Out {M.n})")) [];
      Run.eq ~show:qshow (codes (f "(M.Out {n})")) [];
      Run.eq ~show:qshow (codes (f "(M.Out {N.n})")) [ "type/mixed-qualifier" ];
      Run.eq ~show:qshow (codes (f "(M.Out {n M.n})")) [ "parse/duplicate-binder" ])

(* the inline-constructor qualifier is checked against the constructor's resolved module *)
let init_qual_inline2 () =
  let mo = "(module M (type o (| (Out (record (n : int))) (Two (record (a : int) (b : int))) Empty)))\n(module N (type u (record (n : int) (b : int))))\n" in
  Run.register "infer: an inline record pattern (Out {M.n}) under (open M) is clean" (fun () ->
      Run.eq ~show:qshow (codes (mo ^ "(open M)\n(fn g ((x : M.o)) : int (match x ((Out {M.n}) n) (_ 0)))")) []);
  Run.register "infer: an inline record pattern (Out {M.n}) inside M is clean" (fun () ->
      Run.eq ~show:qshow
        (codes "(module M (type o (| (Out (record (n : int))) Empty)) (fn g ((x : o)) : int (match x ((Out {M.n}) n) (_ 0))))") []);
  Run.register "infer: an inline record pattern under a nested constructor: the full path resolves, a partial one not in scope is refused" (fun () ->
      let ab = "(module A (module B (type o (| (Out (record (n : int))) Empty))))\n" in
      let f p = ab ^ "(fn g ((x : A.B.o)) : int (match x (" ^ p ^ " n) (_ 0)))" in
      Run.eq ~show:qshow (codes (f "(A.B.Out {A.B.n})")) [];
      Run.eq ~show:qshow (codes (f "(A.B.Out {B.n})")) [ "type/mixed-qualifier" ];
      (* under (open A) the partial path B resolves to the same constructor *)
      Run.eq ~show:qshow (codes (ab ^ "(open A)\n(fn g ((x : A.B.o)) : int (match x ((A.B.Out {B.n}) n) (_ 0)))")) []);
  Run.register "infer: an inline record pattern naming a different module is refused, once even when the listing is mixed too" (fun () ->
      let f p = mo ^ "(fn g ((x : M.o)) : int (match x (" ^ p ^ " a) (_ 0)))" in
      Run.eq ~show:qshow (codes (f "(M.Two {N.a b})")) [ "type/mixed-qualifier" ];
      Run.eq ~show:qshow (codes (f "(M.Two {M.a N.b})")) [ "type/mixed-qualifier" ])
