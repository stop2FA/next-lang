(* modules, signatures, functors, open, file-level sig (03 §2.4, §4.5). *)

let init () =
  (* a sig's (macro m) must be defined by the module *)
  Run.register "modules: a sig macro the module does not define" (fun () ->
    Run.eq ~show:(String.concat ",") (Testlib.codes "(module M (sig (macro m) (val a : int)) (val a : int 1))") ["type/missing-item"];
    Run.eq ~show:(String.concat ",")
      (Testlib.codes "(module M (sig (macro m) (val a : int)) (val a : int 1) (defmacro m :usage \"(m x)\" ((_ x) x)))") [];
    Run.eq ~show:(String.concat ",") (Testlib.codes "(sig S (macro m))\n(val a : int 1)") ["type/missing-item"];
    Run.eq ~show:(String.concat ",")
      (Testlib.codes "(sig S (macro m))\n(defmacro m :usage \"(m x)\" ((_ x) x))\n(val a : int (m 1))") []);
  Run.register "modules: Nel abstract type" (fun () ->
    let src = "(module Nel (sig (type (t a)) (val make : (-> (list a) (option (t a)))) (val head : (-> (t a) a))) (type (t a) (record (hd : a) (tl : (list a)))) (fn make ((l : (list a))) : (option (t a)) (match l ([] None) ((:: h r) (Some {hd h tl r})))) (fn head ((n : (t a))) : a (. n hd)) (fn extra ((n : (t a))) : int 1))\n" in
    Run.eq (Testlib.codes (src ^ "(val h : (option int) (Option.map Nel.head (Nel.make [1 2])))")) [];
    Run.eq (Testlib.codes (src ^ "(val x : int (Nel.extra (Nel.make [1])))")) ["type/unbound"];
    Run.eq (Testlib.codes (src ^ "(val r : (list int) (match (Nel.make [1]) ((Some n) (. n tl)) (None [])))")) ["type/unbound"];
    Run.eq (Testlib.codes (src ^ "(val b : bool (= (Nel.make [1]) (Nel.make [1])))")) ["type/not-comparable"]);
  Run.register "modules: missing item" (fun () ->
    Run.eq (Testlib.codes "(module M (sig (val f : (-> int int))) (val x : int 1))") ["type/missing-item"]);
  Run.register "modules: sig type too specific" (fun () ->
    Run.eq (Testlib.codes "(module M (sig (val id : (-> a a))) (fn id ((x : int)) : int x))") ["type/mismatch"]);
  Run.register "modules: open and qualified" (fun () ->
    Run.eq (Testlib.codes "(module M (val x : int 1))\n(open M)\n(val y : int (+ x M.x))") []);
  Run.register "modules: named sig and functor" (fun () ->
    Run.eq (Testlib.codes "(module IntOrd (type t int) (fn compare ((a : int) (b : int)) : int (Int.compare a b)))\n(sig ORD (type t) (val compare : (-> t t int)))\n(functor Max ((X : ORD)) (fn max ((a : X.t) (b : X.t)) : X.t (if (> (X.compare a b) 0) a b)))\n(module MaxInt (Max IntOrd))\n(val m : int (MaxInt.max 1 2))") []);
  Run.register "modules: file-level sig hides" (fun () ->
    Run.eq (Testlib.codes "(sig T (val f : (-> int int)))\n(fn f ((x : int)) : int x)\n(fn g ((x : int)) : int x)") []);
  Run.register "modules: a first-form sig is the file sig, not a named sig" (fun () ->
    Run.eq (Testlib.codes "(sig S (val compare : (-> int int int)))\n(functor F ((X : S)) (val z : int 0))") ["type/missing-item"; "type/unbound"]);
  Run.register "modules: abstract alias does not leak" (fun () ->
    Run.eq (Testlib.codes "(module M (sig (type t) (val f : (-> t int))) (type t int) (fn f ((v : t)) : int v))\n(val a : int (M.f 1))") ["type/mismatch"]);
  Run.register "modules: unknown signature" (fun () ->
    Run.eq (Testlib.codes "(functor F ((X : NOPE)) (val z : int 0))") ["type/unbound"]);
  Run.register "modules: functor body diagnostics are not repeated per application" (fun () ->
    Run.eq
      (Testlib.codes "(functor F ((X : (sig (type t) (val v : t)))) (fn get ((u : int)) : int X.v))\n(module A (type t string) (val v : string \"s\"))\n(module B (F A))")
      ["type/mismatch"]);
  Run.register "modules: functor argument missing an item" (fun () ->
    Run.eq
      (Testlib.codes "(module A (type t int))\n(sig S (type t) (val v : t))\n(functor F ((X : S)) (val z : int 0))\n(module B (F A))")
      ["type/missing-item"]);
  Run.register "modules: typed AST of signatures" (fun () ->
    let f = Testlib.tast_file ~name:"test" "(sig T (type u) (val f : (-> u int)))\n(type u int)\n(fn f ((x : u)) : int x)" in
    (* the module name is the file's, not the file sig's *)
    Run.eq f.Nl.Tast.module_name "Test";
    (match f.file_sig with
    | Some [ SigType ("u", 0, None, _, []); SigVal ("f", s, _) ] -> Run.eq (Nl.Ty.to_string s.body) "(-> u int)"
    | _ -> failwith "file_sig");
    let tops, _ = Testlib.check "(module A (type t int))\n(sig S (type t))\n(functor F ((X : S)) (sig (val z : int)) (val z : int 0))\n(module B (F A))" in
    match tops with
    | [ TModule { sg = None; _ }; TSig { name = "S"; _ };
        TFunctor { params = [ ("X", Some "S", [ SigType ("t", 0, None, _, []) ]) ]; sg = Some [ SigVal ("z", _, _) ]; _ }; TModuleApp { functor_ = ([], "F"); arg = ([], "A"); _ } ] -> ()
    | _ -> failwith "tops");
  Run.register "modules: functor parameter types are distinct from an outer module X" (fun () ->
    let src = "(module X (type t (| A B)) (val v : t A))\n(val w : X.t X.v)\n(sig S (type t))\n(functor F ((X : S)) (fn get ((u : int)) : X.t w))" in
    Run.eq (Testlib.codes src) ["type/mismatch"];
    match Testlib.diags src with
    | [ d ] ->
        Run.contains d.message "X.t";
        if String.length d.message > 0 && (try ignore (Str.search_forward (Str.regexp_string "$param") d.message 0); true with Not_found -> false) then
          failwith d.message
    | _ -> failwith "one diagnostic");
  Run.register "modules: sig type definitions are compared" (fun () ->
    Run.eq (Testlib.codes "(module M (sig (type t (| A B)) (val a : t)) (type t int) (val a : t 1))") ["type/mismatch"];
    Run.eq (Testlib.codes "(module M (sig (type t (| A B))) (type t (| A C)))") ["type/mismatch"];
    Run.eq (Testlib.codes "(module M (sig (type t (| A (B int))) (val a : t)) (type t (| A (B string))) (val a : t A))") ["type/mismatch"];
    Run.eq (Testlib.codes "(module M (sig (type r (record (x : int)))) (type r (record (mutable x : int))))") ["type/mismatch"];
    Run.eq (Testlib.codes "(module M (sig (type (t a) (| A (B a))) (val a : (t int))) (type (t a) (| A (B a))) (val a : (t int) (B 1)))\n(val b : (M.t int) (M.B 2))") []);
  Run.register "modules: application drops re-elaboration diagnostics" (fun () ->
    Run.eq
      (Testlib.codes "(module IntOrd (type t int))\n(sig ORD (type t))\n(functor F ((X : ORD)) (fn bad ((a : X.t)) : (result int (| (Bad X.t))) (Error (Bad a))))\n(module N (F IntOrd))")
      [];
    Run.eq
      (Testlib.codes "(module A (type t int))\n(sig S (type t) (val v : t))\n(functor F ((X : S)) (val z : int 0))\n(module B (F A))")
      ["type/missing-item"]);
  Run.register "modules: sig types with derive or sendable" (fun () ->
    (* a sig's derive clause declares the derived functions (08 §3.4), which the module provides *)
    Run.eq (Testlib.codes "(module M (sig (type t (derive show)) (val a : t)) (type t int (derive show)) (val a : t 1))") [];
    Run.eq (Testlib.codes "(module M (sig (type t sendable) (val a : t)) (type t int) (val a : t 1))") [];
    Run.eq (Testlib.codes "(module M (sig (type t (| A B) (derive show)) (val a : t)) (type t (| A B) (derive show)) (val a : t A))") []);
  Run.register "modules: hidden-field message" (fun () ->
    let src = "(module M (sig (type t) (val mk : (-> int t))) (type t (record (x : int))) (fn mk ((i : int)) : t {x i}))\n(val b : int (. (M.mk 1) bogus))" in
    match Testlib.diags src with
    | [ d ] -> Run.eq ~show:Fun.id d.message "M.t is abstract outside its module; it has no visible fields"
    | _ -> failwith "one diagnostic");
  (* GADTs in signatures *)
  let e_sig = "(type (expr a) (gadt (Int ((n : int)) (expr int)) (Neg ((e : (expr int))) (expr int))))" in
  let e_run = "(fn run ((e : (expr a))) : a (match e ((Int n) n) ((Neg e) (- 0 (run e)))))" in
  Run.register "modules: a transparent GADT in a sig" (fun () ->
    let src =
      "(module E (sig " ^ e_sig ^ " (val run : (-> (expr int) int))) " ^ e_sig ^ " " ^ e_run ^ ")\n"
      ^ "(fn client ((e : (E.expr a))) : a (match e ((E.Int n) (+ n 1)) ((E.Neg x) (E.run x))))\n(val v : int (client (E.Neg (E.Int 3))))"
    in
    Run.eq ~show:(String.concat ",") (Testlib.codes src) []);
  Run.register "modules: renamed constructor variables are the same definition" (fun () ->
    let pre = "(type z (| Z)) (type (s n) (| (S n)))\n" in
    let sg = "(sig (type (vec n a) (gadt (Nil () (vec z a)) (Cons ((y : b) (ys : (vec m b))) (vec (s m) b)))))" in
    Run.eq ~show:(String.concat ",") (Testlib.codes (pre ^ "(module V " ^ sg ^ " (type (vec n a) (gadt (Nil () (vec z a)) (Cons ((x : a) (xs : (vec n a))) (vec (s n) a)))))")) [];
    let bad = Testlib.codes (pre ^ "(module V " ^ sg ^ " (type (vec n a) (gadt (Nil () (vec z a)) (Cons ((x : a) (xs : (vec n a))) (vec n a)))))") in
    let variant = Testlib.codes "(module M (sig (type t (| A (B int)))) (type t (| A (B string))))" in
    Run.eq ~show:(String.concat ",") bad variant;
    Run.eq ~show:(String.concat ",") bad ["type/mismatch"]);
  Run.register "modules: an abstract GADT in a sig" (fun () ->
    let m =
      "(module E (sig (type (expr a)) (val int : (-> int (expr int))) (val run : (-> (expr int) int))) " ^ e_sig
      ^ " (fn int ((n : int)) : (expr int) (Int n)) " ^ e_run ^ ")\n"
    in
    Run.eq ~show:(String.concat ",") (Testlib.codes (m ^ "(val v : int (E.run (E.int 3)))")) [];
    Run.eq ~show:(String.concat ",") (Testlib.codes (m ^ "(fn f ((e : (E.expr int))) : int (match e ((E.Int n) n) (_ 0)))")) ["type/unbound"];
    let vm = "(module V (sig (type t) (val mk : (-> int t))) (type t (| (A int))) (fn mk ((n : int)) : t (A n)))\n" in
    Run.eq ~show:(String.concat ",") (Testlib.codes (vm ^ "(fn f ((e : V.t)) : int (match e ((V.A n) n) (_ 0)))")) ["type/unbound"]);
  (* GADTs through functor parameters and signatures *)
  let sh = String.concat "," in
  let fsig = "(sig (type (expr a) (gadt (Int ((n : int)) (expr int)) (Bool ((b : bool)) (expr bool)))) (val zero : (expr int)))" in
  let ydef = "(type (expr a) (gadt (Int ((n : int)) (expr int)) (Bool ((b : bool)) (expr bool))))" in
  Run.register "modules: a functor parameter's transparent GADT refines" (fun () ->
    let f body = "(functor F ((X : " ^ fsig ^ ")) " ^ body ^ ")\n" in
    let app = "(module Y " ^ ydef ^ " (val zero : (expr int) (Int 0)))\n(module Z (F Y))\n" in
    Run.eq ~show:sh (Testlib.codes (f "(fn ev ((e : (X.expr a))) : a (match e ((X.Int n) n) ((X.Bool b) b)))" ^ app)) [];
    Run.eq ~show:sh (Testlib.codes (f "(fn ev ((e : (X.expr int))) : int (match e ((X.Int n) n)))" ^ app)) [];
    Run.eq ~show:sh (Testlib.codes (f "(fn ev ((e : (X.expr int))) : int (match e ((X.Bool b) 0)))")) ["total/nonexhaustive"; "total/redundant-arm"];
    Run.eq ~show:sh (Testlib.codes (f "(fn ev ((e : (X.expr a))) : a (match e ((X.Int n) true) ((X.Bool b) b)))")) ["type/mismatch"];
    (* a mismatching argument is still rejected *)
    let bad = "(module Y (type (expr a) (gadt (Int ((n : int)) (expr bool)) (Bool ((b : bool)) (expr bool)))) (val zero : (expr bool) (Int 0)))\n(module Z (F Y))" in
    Run.eq ~show:sh (Testlib.codes (f "(fn z () : int 0)" ^ bad)) ["type/mismatch"; "type/mismatch"];
    (* an abstract parameter type stays unknown *)
    Run.eq ~show:sh
      (Testlib.codes (ydef ^ "\n(functor F ((X : (sig (type t)))) (fn f ((e : (expr X.t))) : int (match e ((Int n) n) (_ 0))))"))
      ["type/gadt-not-abstract"]);
  Run.register "modules: sealed constructors take the signature's types" (fun () ->
    let m =
      "(module M (sig (type u) (type (t a) (gadt (C ((x : u)) (t u)) (D ((b : bool)) (t bool)))) (val mk : (-> int u))) "
      ^ "(type u int) (type (t a) (gadt (C ((x : u)) (t u)) (D ((b : bool)) (t bool)))) (fn mk ((n : int)) : u n))\n"
    in
    Run.eq ~show:sh
      (Testlib.codes (m ^ "(fn f ((e : (M.t a))) : int (match e ((M.C _) 1) ((M.D _) 2)))\n(val v : int (+ (f (M.C (M.mk 1))) (f (M.D true))))"))
      [];
    (* [u] is abstract outside: M.C does not take an int, and (M.t int) is not (M.t M.u) *)
    Run.eq ~show:sh (Testlib.codes (m ^ "(val v : (M.t M.u) (M.C 5))")) ["type/mismatch"];
    Run.eq ~show:sh (Testlib.codes (m ^ "(val v : (M.t int) (M.C (M.mk 5)))")) ["type/mismatch"];
    (* the variant analogue *)
    let v = "(module M (sig (type u) (type t (| (C u))) (val mk : (-> int u))) (type u int) (type t (| (C u))) (fn mk ((n : int)) : u n))\n" in
    Run.eq ~show:sh (Testlib.codes (v ^ "(val a : M.t (M.C 5))")) ["type/mismatch"];
    Run.eq ~show:sh (Testlib.codes (v ^ "(fn h ((e : M.t)) : int (match e ((M.C x) (+ x 1))))")) ["type/mismatch"];
    Run.eq ~show:sh (Testlib.codes (v ^ "(val a : M.t (M.C (M.mk 5)))")) [];
    (* records likewise *)
    let r = "(module M (sig (type u) (type r (record (x : u))) (val mk : (-> int u))) (type u int) (type r (record (x : u))) (fn mk ((n : int)) : u n))\n(open M)\n" in
    Run.eq ~show:sh (Testlib.codes (r ^ "(fn g ((a : M.r)) : int (. a x))")) ["type/mismatch"];
    Run.eq ~show:sh (Testlib.codes (r ^ "(val b : M.r {x 5})")) ["type/mismatch"];
    Run.eq ~show:sh (Testlib.codes (r ^ "(fn g ((a : M.r)) : M.u (. a x))\n(val c : M.r {x (M.mk 1)})")) [])
