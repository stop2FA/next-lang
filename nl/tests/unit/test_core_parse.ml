open Nl.Ast

let tops s = (Nl.Reader.read_string ~file:"t" s).tops
let prog s = Nl.Core_parse.program (tops s)
let codes s = List.map Nl.Diag.code (snd (prog s))
let parse_ty s = Nl.Core_parse.ty (List.hd (tops s)).form
let clean file =
  let src = Run.read file in
  Run.eq (List.map Nl.Diag.code (snd (Nl.Core_parse.program (Nl.Reader.read_string ~file src).tops))) []

let bad name form shape src = Run.register ("core: bad-form " ^ name) (fun () ->
  let ts, ds = prog src in
  Run.eq (List.map Nl.Diag.code ds) [ "parse/bad-form" ];
  Run.eq (List.length ts) 0;
  match ds with
  | [ d ] ->
      Run.contains d.message ("malformed `" ^ form ^ "`");
      Run.eq d.expected (Some shape)
  | _ -> failwith "one diagnostic")

let init () =
  Run.register "core: basics-let-chain parses clean" (fun () -> clean "examples/basics-let-chain.nl");
  Run.register "core: basics-accumulate parses clean" (fun () -> clean "examples/basics-accumulate.nl");
  Run.register "core: fn shape" (fun () ->
    match fst (prog "(fn add ((x : int) (y : int)) : int (partial \"r\") (+ x y))") with
    | [{ t = Fn { name; params; attrs = [Partial "r"]; _ }; _ }] -> Run.eq name.name "add"; Run.eq (List.length params) 2
    | _ -> failwith "shape");
  Run.register "core: thunk fn" (fun () ->
    match fst (prog "(fn f () : int 1)") with
    | [{ t = Fn { params = []; body = { e = ELit (LInt 1); _ }; _ }; _ }] -> ()
    | _ -> failwith "shape");
  Run.register "core: literals and unit" (fun () ->
    match fst (prog "(val x : unit (tuple -7 () 'a' \"s\" 1.5 true))") with
    | [{ t = Val { body = { e = ETuple [ {e = ELit (LInt (-7)); _}; {e = ELit LUnit; _}; {e = ELit (LChar 'a'); _};
        {e = ELit (LString "s"); _}; {e = ELit (LFloat "1.5"); _}; {e = ELit (LBool true); _} ]; _ }; _ }; _ }] -> ()
    | _ -> failwith "shape");
  Run.register "core: ctors and qualified names" (fun () ->
    match fst (prog "(val x : int (f None (Some 1) List.map M.N.C M.N.c))") with
    | [{ t = Val { body = { e = EApp (_, [
        { e = ECtor ([], "None", []); _ }; { e = ECtor ([], "Some", [ _ ]); _ };
        { e = EVar (["List"], { name = "map"; _ }); _ };
        { e = ECtor (["M"; "N"], "C", []); _ }; { e = EVar (["M"; "N"], { name = "c"; _ }); _ } ]); _ }; _ }; _ }] -> ()
    | _ -> failwith "shape");
  Run.register "core: operators are applications" (fun () ->
    match fst (prog "(val x : int (+ 1 2))") with
    | [{ t = Val { body = { e = EApp ({ e = EVar ([], { name = "+"; _ }); _ }, [ _; _ ]); _ }; _ }; _ }] -> ()
    | _ -> failwith "shape");
  Run.register "core: record, update, field" (fun () ->
    match fst (prog "(val x : int (. {r with a 1 b 2} a))") with
    | [{ t = Val { body = { e = EField ({ e = EUpdate (_, [ _; _ ]); _ }, { name = "a"; _ }); _ }; _ }; _ }] -> ()
    | _ -> failwith "shape");
  Run.register "core: marks carried on idents" (fun () ->
    let s = List.hd (tops "(val x : int y)") in
    let rec setmark (t : Nl.Sexp.t) = match t.node with
      | Atom (Ident, "y") -> { t with mark = Some 3 } | List (b, l) -> { t with node = List (b, List.map setmark l) } | _ -> t in
    match Nl.Core_parse.program [ { s with form = setmark s.form } ] with
    | [{ t = Val { body = { e = EVar (_, { mark = Some 3; _ }); _ }; _ }; _ }], [] -> ()
    | _ -> failwith "shape");
  Run.register "core: type decls" (fun () ->
    match fst (prog "(type (t a) (| Leaf (Node (t a) a)) (derive show)) (type p (record (x : int) (mutable y : int (key \"k\")))) (type al (list int) (and b (| B)))") with
    | [ { t = Type [ { tparams = ["a"]; tdef = Variant ([ ("Leaf", []); ("Node", [ _; _ ]) ], []); derive = ["show"]; _ } ]; _ };
        { t = Type [ { tdef = Record [ { fmutable = false; _ }; { fmutable = true; fattrs = [ _ ]; _ } ]; _ } ]; _ };
        { t = Type [ { tdef = Alias _; _ }; { tdef = Variant ([ ("B", []) ], []); _ } ]; _ } ] -> ()
    | _ -> failwith "shape");
  Run.register "core: modules, functors, sigs" (fun () ->
    match fst (prog "(module M (sig (type t) (val f : (-> t int)) (macro m) (measure q ((x : t)) : int) (invariant ((x : t)) (<= 0 (q x)))) (type t int))\n(module A (F X.Y))\n(functor F ((X : S) (Y : (sig (type t)))) (val v : int 1))\n(sig S (type t) (type u (| U)))\n(open Foo.Bar)(require yojson)(import A.B (ocaml \"p.nli\"))(test \"t\" 1)(property \"p\" ((x g)) 1)(measure foo ((x : int)) : int x)(pred p ((x : int)) true)(qualifier q ((v : int)) true)(invariant ((x : t)) true)") with
    | [ { t = Module { sg = Some [ SType (_, [], None, _); SVal _; SMacro _; SMeasure (_, [ _ ], _); SInvariant (_, TVar "t", _) ]; body = [ _ ]; _ }; _ };
        { t = ModuleApp { functor_ = ([], "F"); arg = (["X"], "Y"); _ }; _ };
        { t = Functor { params = [ (_, SigName ([], "S")); (_, SigInline [ _ ]) ]; body = [ _ ]; _ }; _ };
        { t = Sig { items = [ SType (_, _, None, _); SType (_, _, Some (Variant _), _) ]; _ }; _ };
        { t = Open ["Foo"; "Bar"]; _ }; { t = Require ["yojson"]; _ };
        { t = Import (["A"; "B"], Some "p.nli"); _ }; { t = Test ("t", _); _ };
        { t = Property ("p", [ _ ], _); _ }; { t = Measure { params = [ _ ]; _ }; _ }; { t = Pred { params = [ _ ]; _ }; _ };
        { t = Qualifier _; _ }; { t = Invariant { binder = (_, TVar "t"); _ }; _ } ] -> ()
    | _ -> failwith "shape");
  Run.register "core: expression forms" (fun () ->
    Run.eq (codes "(val x : int (do (set! r 1) (deref r) (ref 2) (todo \"m\") (unreachable) (assert (> x 0)) (: 1 int) (lambda ((x : int) y) x) (letrec ((f (n) (f n))) (f 1)) (parallel p (a 1) (b 2) a) (unsafe_sendable r \"why\") [1 2] (let? ((x 1)) x)))") []);
  Run.register "core: bad record" (fun () -> Run.eq (codes "(val x : int {a 1 b})") ["parse/bad-form"]);
  Run.register "core: duplicate binder" (fun () ->
    Run.eq (codes "(fn f ((p : (tuple int int))) : int (match p ((tuple a a) a)))") ["parse/duplicate-binder"]);
  Run.register "core: or alternatives may rebind" (fun () ->
    Run.eq (codes "(fn f ((p : int)) : int (match p ((or (Some a) (Some a)) a) (_ 0)))") []);
  Run.register "core: refutable let keeps the form" (fun () ->
    let ts, ds = prog "(val x : int (let (((Some y) None)) y))" in
    Run.eq (List.map Nl.Diag.code ds) ["total/refutable-let"]; Run.eq (List.length ts) 1);
  Run.register "core: irrefutable lets" (fun () ->
    Run.eq (codes "(val x : int (let (((tuple a _) t) ({p q} r) ((: z int) 1)) a))") []);
  Run.register "core: types" (fun () ->
    match parse_ty "(-> (x : int) (result (list a) (| NotFound (Bad string))))" with
    | Ok (TArrow ([Some "x", TName ([], "int", [])], TResult (TName ([], "list", [TVar "a"]), Row ["NotFound", []; "Bad", [TName ([], "string", [])]]))) -> ()
    | _ -> failwith "shape");
  Run.register "core: more types" (fun () ->
    (match parse_ty "{x : int | (> x 0)}" with Ok (TRefine ("x", TName ([], "int", []), _)) -> () | _ -> failwith "refine");
    (match parse_ty "(sendable (iarray (M.t int)))" with
     | Ok (TSendable (TName ([], "iarray", [ TName (["M"], "t", [ _ ]) ]))) -> () | _ -> failwith "sendable");
    (match parse_ty "(result int string)" with Ok (TResult (_, RowType _)) -> () | _ -> failwith "rowtype");
    (match parse_ty "(tuple int a)" with Ok (TTuple [ _; TVar "a" ]) -> () | _ -> failwith "tuple"));
  Run.register "core: patterns" (fun () ->
    let p s = Nl.Core_parse.pat (List.hd (tops s)).form in
    (match p "(or (:: h t) [a b] (as (tuple x _) y))" with Ok (POr [ PCons _; PList [ _; _ ]; PAs (PTuple _, _) ]) -> () | _ -> failwith "p1");
    (match p "{f g}" with Ok (PRecord [ _; _ ]) -> () | _ -> failwith "p2");
    (match p "(: (M.C 1) int)" with Ok (PAnnot (PCtor (["M"], "C", [ PLit (LInt 1) ]), _)) -> () | _ -> failwith "p3"));
  Run.register "core: guard clause" (fun () ->
    match fst (prog "(fn f ((n : int)) : int (match n (x (when (> x 0)) 1) (_ 0)))") with
    | [{ t = Fn { body = { e = EMatch (_, [{ guard = Some _; _ }; { guard = None; _ }]); _ }; _ }; _ }] -> ()
    | _ -> failwith "shape");
  Run.register "core: broken tops skipped" (fun () ->
    let r = Nl.Reader.read_string ~file:"t" "(val x : int (if" in
    Run.eq (Nl.Core_parse.program r.tops) ([], []));
  bad "f()" "application" "(f expr+)" "(val x : int (f))";
  bad "if" "if" "(if cond then else)" "(val x : int (if true 1))";
  bad "fn" "fn parameter" "(x : type)" "(fn f (x) : int 1)";
  bad "fn attr" "fn attribute"
    "(partial \"reason\") | (decreases expr) | (requires pred) | (ensures pred) | (budget int) | (lint-allow NAME \"reason\") | (affine tyvar+) | (borrow param+)"
    "(fn f ((x : int)) : int (what 1) 2)";
  bad "val" "val" "(val name : type expr)" "(val x int 1)";
  bad "type" "constructor" "Ctor or (Ctor type+) or (Ctor (record (f : type)+))" "(type t (| (C)))";
  bad "module" "module" "(module Name sig? top*)" "(module m)";
  bad "module app" "f" "a top-level form: fn val type module functor sig open require import test test-io property example"
    "(module A (f X))";
  bad "functor" "functor" "(functor Name ((X : sigexpr)+) sig? top*)" "(functor F (X) (val v : int 1))";
  bad "sig" "sig" "(sig Name sigitem*)" "(sig s)";
  bad "lambda" "lambda" "(lambda (lparam*) expr)" "(val x : int (lambda x x))";
  bad "let" "let" "(let ((x expr) | (pattern expr))+ body)" "(val x : int (let (x 1) x))";
  bad "match" "match clause" "(pattern expr) or (pattern (when expr) expr)" "(val x : int (match x (a b c d)))";
  bad "field" "." "(. expr f:ident)" "(val x : int (. r))";
  bad "record" "record" "{f:ident expr ...} or {r:expr with f:ident expr ...}" "(val x : int {a 1 b})";
  bad "update no fields" "record update" "{f:ident expr ...} or {r:expr with f:ident expr ...}" "(val x : int {r with})";
  bad "type syntax" "->" "(-> argty+ type)" "(val x : (-> int) 1)";
  bad "refinement" "refinement" "{x : type | pred}" "(val x : {x int | p} 1)";
  bad "top-only head" "open" "an expression (this form is only allowed at top level)" "(val x : int (open M))";
  bad "defmacro" "defmacro" "no defmacro/splice after expansion (they are removed by the expander)" "(defmacro m)";
  bad "qualified" "name" "an identifier or Module.name" "(val x : int A.b.C)";
  Run.register "core: duplicate binder path is the second occurrence" (fun () ->
    match snd (prog "(fn f ((p : (tuple int int))) : int (match p ((tuple a a) a)))") with
    | [ d ] -> Run.eq d.primary.path [ 0; 5; 2; 0; 2 ]
    | _ -> failwith "one diagnostic");
  (* one definition per name in a scope *)
  Run.register "core: duplicate top-level definitions" (fun () ->
    (match snd (prog "(fn f ((x : int)) : int x)\n(fn f ((x : int)) : int (+ x 1))\n(val v : int (f 1))") with
    | [ d ] ->
        Run.eq d.code "parse/duplicate-binder";
        Run.eq d.primary.path [ 1; 1 ];
        Run.eq (List.map (fun ((si : Nl.Diag.span_info), _) -> si.path) d.secondary) [ [ 0; 1 ] ];
        Run.eq ~show:Fun.id d.message "`f` is defined twice in this scope"
    | ds -> failwith (Printf.sprintf "%d diags" (List.length ds)));
    Run.eq (codes "(fn f ((x : int)) : int x)\n(val f : int 1)") [ "parse/duplicate-binder" ];
    Run.eq (codes "(module M (val a : int 1) (val a : int 2))") [ "parse/duplicate-binder" ];
    Run.eq (codes "(module M (val a : int 1))\n(module M (val a : int 2))") [ "parse/duplicate-binder" ];
    Run.eq (codes "(sig S (val a : int))\n(sig S (val b : int))") [ "parse/duplicate-binder" ];
    Run.eq (codes "(val a : int 1)\n(module M (val a : int 2))") [];
    Run.eq (codes "(val v : int (letrec ((g (x) x) (g (y) y)) (g 1)))") [ "parse/duplicate-binder" ]);
  Run.register "core: duplicate params" (fun () ->
    Run.eq (codes "(fn f ((x : int) (x : int)) : int x)") [ "parse/duplicate-binder" ];
    Run.eq (codes "(val v : int (lambda (a a) a))") [ "parse/duplicate-binder" ]);
  Run.register "core: unit pattern in let is irrefutable" (fun () ->
    Run.eq (codes "(val x : int (let ((() (g 1))) 1))") [])

let () =
  Run.register "core parse: unsafe_sendable reason" (fun () ->
    Run.eq (codes "(val v : int (unsafe_sendable x r))") [ "send/unsafe-reason" ];
    Run.eq (codes "(val v : int (unsafe_sendable x \"\"))") [ "send/unsafe-reason" ];
    Run.eq (codes "(val v : int (unsafe_sendable x \"ok\"))") []);
  Run.register "core parse: sig (type t sendable) keeps the flag" (fun () ->
    let flag src =
      match fst (prog src) with
      | [ { t = Sig { items = [ SType (_, [], None, b) ]; _ }; _ } ] -> b.tsendable
      | _ -> failwith "shape"
    in
    Run.eq (flag "(sig S (type t sendable))") true;
    Run.eq (flag "(sig S (type t))") false)

(* structured gadt constructors (03 §4.4) *)
let () =
  Run.register "core parse: gadt constructors" (fun () ->
    match fst (prog "(type (expr a) (gadt (Int ((n : int)) (expr int)) (Nil () (vec z a))))") with
    | [ { t = Type [ { tdef = Gadt [ g1; g2 ]; _ } ]; _ } ] ->
        Run.eq g1.gname.name "Int";
        (match g1.gargs with
         | [ (n, TName ([], "int", [])) ] -> Run.eq n.name "n"
         | _ -> failwith "g1 args");
        Run.eq g1.gresult (TName ([], "expr", [ TName ([], "int", []) ]));
        Run.eq g2.gname.name "Nil";
        Run.eq (List.length g2.gargs) 0;
        Run.eq g2.gresult (TName ([], "vec", [ TVar "z"; TVar "a" ]));
        Run.eq g2.gpath [ 0; 2; 2 ]
    | _ -> failwith "shape");
  Run.register "core parse: malformed gctors are parse/bad-form" (fun () ->
    let chk src shape =
      let _, ds = prog src in
      Run.eq (List.map Nl.Diag.code ds) [ "parse/bad-form" ];
      Run.eq (List.hd ds).expected (Some shape)
    in
    chk "(type t (gadt (Nil (vec z a))))" "(Ctor ((x : type)*) type)";
    chk "(type (e a) (gadt (Lit (-> int (e int)))))" "(Ctor ((x : type)*) type)";
    chk "(type t (gadt))" "(gadt gctor+)");
  Run.register "core parse: gctor argument names are distinct" (fun () ->
    Run.eq (codes "(type t (gadt (P ((x : int) (x : int)) t)))") [ "parse/duplicate-binder" ]);
  Run.register "ast: tydef_text of a gadt" (fun () ->
    match fst (prog "(type (expr a) (gadt (Int ((n : int)) (expr int)) (Nil () (vec z a))))") with
    | [ { t = Type [ { tdef; _ } ]; _ } ] ->
        Run.eq (tydef_text tdef) "(gadt (Int ((n : int)) (expr int)) (Nil () (vec z a)))"
    | _ -> failwith "shape");
  Run.register "nli: a gadt definition is parse/bad-form" (fun () ->
    match Nl.Nli.parse ~file:"g.nli" "(type (e a) (gadt (Int ((n : int)) (e int))))" with
    | Error [ d ] ->
        Run.eq d.code "parse/bad-form";
        Run.eq d.message "gadt definitions are not supported in .nli files in v0; declare the type opaque"
    | _ -> failwith "expected one diagnostic")

(* (example EXPR) a top-level form, reasons required *)
let init_examples () =
  let one_diag src =
    match snd (prog src) with [ d ] -> d | ds -> failwith (Printf.sprintf "expected one diagnostic, got %d" (List.length ds))
  in
  Run.register "core: example is a top-level form holding one expression" (fun () ->
    (match fst (prog "(example (= 1 1))") with
     | [ { t = Example { e = EApp _; _ }; loc; _ } ] -> Run.eq (loc.start.line, loc.start.col) (1, 1)
     | _ -> failwith "shape");
    (match fst (prog "(module M (example (= 1 1)))") with
     | [ { t = Module { body = [ { t = Example _; _ } ]; _ }; _ } ] -> ()
     | _ -> failwith "shape in a module");
    List.iter
      (fun src ->
        let d = one_diag src in
        Run.eq d.code "parse/bad-form";
        Run.eq d.expected (Some "(example expr)"))
      [ "(example)"; "(example 1 2)" ]);
  Run.register "core: an example whose result is always true is refused" (fun () ->
    List.iter
      (fun src ->
        let d = one_diag src in
        Run.eq ~show:Fun.id d.code "parse/bad-form";
        Run.eq ~show:Fun.id d.message "an example must be able to fail: its result is always true")
      [ "(example true)"; "(example (let ((x 1)) true))"; "(example (letrec ((f (y) y)) true))"; "(example (if (= 1 1) true true))";
        "(example (match 1 (1 true) (_ (when false) true) (_ true)))"; "(example (do (ignore 1) (let ((y 2)) true)))";
        "(example (: true bool))"; "(example (and true))"; "(example (and true true))"; "(example (or true x))";
        "(example (or x true))"; "(example (not false))" ];
    List.iter (fun src -> Run.eq (codes src) [])
      [ "(example (if (= 1 1) true false))"; "(example (match 1 (1 true) (_ false)))"; "(example (let ((x 1)) (= x 1)))";
        "(example (do (ignore 1) (= 1 1)))"; "(example (and true x))"; "(example (or false x))"; "(example (not x))";
        "(example (= x true))" ];
    let nli e =
      match Nl.Nli.parse_with_examples ~prelude:true ~file:"l.nli" (Printf.sprintf "(val f : (-> int bool))\n(example %s)\n" e) with
      | Error [ d ] -> (d.code, d.message)
      | Error ds -> failwith (Printf.sprintf "%d diagnostics" (List.length ds))
      | Ok _ -> ("ok", "")
    in
    List.iter
      (fun e -> Run.eq (nli e) ("parse/bad-form", "an example must be able to fail: its result is always true"))
      [ "(let ((g (lambda ((x : int)) (L.f x)))) true)"; "(and true)"; "(and true true)"; "(or true (L.f 1))"; "(or (L.f 1) true)";
        "(not false)" ];
    List.iter (fun e -> Run.eq (nli e) ("ok", "")) [ "(and true (L.f 1))"; "(or false (L.f 1))"; "(not (L.f 1))"; "(= (L.f 1) true)" ]);
  Run.register "core: example is top-level only" (fun () ->
    Run.eq (codes "(val v : bool (example true))") [ "parse/bad-form" ]);
  Run.register "core: (lint-allow NAME \"\") and (partial \"\") need a reason" (fun () ->
    List.iter
      (fun src ->
        let d = one_diag src in
        Run.eq d.code "parse/bad-form";
        Run.eq d.message "a reason is required")
      [ "(fn f () : int (partial \"\") 1)"; "(fn f () : int (lint-allow bool-pair \"\") 1)";
        "(val v : int (lint-allow unrefined-int \"\") 1)"; "(type t (lint-allow bool-pair \"\") int)";
        "(type t (record (a : int (lint-allow unrefined-int \"\"))))" ];
    Run.eq (codes "(fn f () : int (partial \" \") 1)") [ "parse/bad-form" ];
    Run.eq (codes "(fn f () : int (lint-allow bool-pair \"   \") 1)") [ "parse/bad-form" ];
    Run.eq (codes "(fn f () : int (partial \"r\") 1)") []);
  Run.register "core: a reason is one line of at most 120 bytes, at every site" (fun () ->
    let sites r =
      [ Printf.sprintf "(fn f () : int (partial \"%s\") 1)" r; Printf.sprintf "(fn f () : int (lint-allow bool-pair \"%s\") 1)" r;
        Printf.sprintf "(val v : int (lint-allow unrefined-int \"%s\") 1)" r; Printf.sprintf "(type t (lint-allow bool-pair \"%s\") int)" r;
        Printf.sprintf "(type t (record (a : int (lint-allow unrefined-int \"%s\"))))" r;
        Printf.sprintf "(val v : int (unsafe_sendable 1 \"%s\"))" r ]
    in
    List.iter
      (fun r ->
        List.iter
          (fun src ->
            let d = one_diag src in
            Run.eq ~show:Fun.id d.code "parse/bad-form";
            Run.eq ~show:Fun.id d.message "a reason is one line of at most 120 bytes")
          (sites r))
      [ String.make 121 'r'; "two\nlines"; "two\\nlines"; "a\\rb" ];
    List.iter (fun src -> Run.eq (codes src) []) (sites (String.make 120 'r'));
    List.iter
      (fun r ->
        let d = one_diag (Printf.sprintf "(val v : int (unsafe_sendable 1 \"%s\"))" r) in
        Run.eq d.code "send/unsafe-reason")
      [ ""; "   "; "\\t" ]);
  Run.register "nli: an (audit ..) reason is required and one line of at most 120 bytes" (fun () ->
    let one r =
      match Nl.Nli.parse ~file:"u.nli" (Printf.sprintf "(val f : (-> int int) (shim \"M.f\") (audit \"%s\"))\n" r) with
      | Error [ d ] -> (d.code, d.message)
      | Error ds -> failwith (Printf.sprintf "%d diagnostics" (List.length ds))
      | Ok _ -> ("ok", "")
    in
    List.iter (fun r -> Run.eq (one r) ("parse/bad-form", "a reason is required")) [ ""; " "; "\\t" ];
    List.iter (fun r -> Run.eq (one r) ("parse/bad-form", "a reason is one line of at most 120 bytes")) [ String.make 121 'r'; "a\nb"; "a\\rb" ];
    Run.eq (one (String.make 120 'r')) ("ok", "");
    match Nl.Nli.parse ~file:"u.nli" "(type t opaque sendable (audit \" \"))\n" with
    | Error [ d ] -> Run.eq (d.code, d.message) ("parse/bad-form", "a reason is required")
    | _ -> failwith "type audit");
  Run.register "nli: a prelude example is a side item, the items unchanged" (fun () ->
    let src =
      "(example (= 1 1))\n(val hd? : (-> (list a) (option a)))\n(example (= (L.hd? [1 2]) (Some 1)))\n(type t opaque)\n(val ui : (-> int int) (target melange))\n(example (= (L.ui 1) 1))\n(example (= (L.hd? [3]) (Some 3)))\n(type w opaque (target melange))\n(val hd2? : (-> (list a) (option a)))\n(example (let ((f (lambda ((x : L.w)) x))) (= (L.hd2? [1]) (Some 1))))\n"
    in
    (match Nl.Nli.parse_with_examples ~prelude:true ~file:"l.nli" src with
     | Ok (items, exs) ->
         Run.eq (List.length items) 5;
         Run.eq ~show:(String.concat "|")
           (List.map (fun (x : Nl.Nli.example) -> x.etext) exs)
           [ "(example (= 1 1))"; "(example (= (L.hd? [1 2]) (Some 1)))"; "(example (= (L.ui 1) 1))"; "(example (= (L.hd? [3]) (Some 3)))";
             "(example (let ((f (lambda ((x : L.w)) x))) (= (L.hd2? [1]) (Some 1))))" ];
         Run.eq (List.map (fun (x : Nl.Nli.example) -> x.eanchor) exs) [ None; Some "hd?"; Some "ui"; Some "ui"; Some "hd2?" ];
         Run.eq (List.map (fun (x : Nl.Nli.example) -> x.emelange) exs) [ false; false; true; false; true ];
         Run.eq (List.map (fun (x : Nl.Nli.example) -> x.espan.start.line) exs) [ 1; 3; 6; 7; 10 ]
     | Error _ -> failwith "prelude parse");
    (match Nl.Nli.parse ~prelude:true ~file:"l.nli" src with Ok items -> Run.eq (List.length items) 5 | Error _ -> failwith "parse");
    match Nl.Nli.parse_with_examples ~prelude:true ~file:"l.nli" "(example)\n(example 1 2)\n" with
    | Error ds -> Run.eq (List.map Nl.Diag.code ds) [ "parse/bad-form"; "parse/bad-form" ]
    | Ok _ -> failwith "malformed examples");
  Run.register "nli: a bodiless lemma is not an example anchor" (fun () ->
    match Nl.Nli.parse_with_examples ~prelude:true ~file:"l.nli" "(val f : (-> int int))\n(lemma f-id ((x : int)) (ensures (= (f x) x)))\n(example (= (L.f 1) 1))\n" with
    | Ok (_, [ x ]) -> Run.eq x.Nl.Nli.eanchor (Some "f")
    | _ -> failwith "parse");
  Run.register "nli: a user .nli example is refused" (fun () ->
    match Nl.Nli.parse ~file:"u.nli" "(val f : (-> int int))\n(example (= (U.f 1) 1))\n" with
    | Error [ d ] ->
        Run.eq d.code "parse/bad-form";
        Run.eq d.message "examples are prelude-only";
        Run.eq d.primary.span.start.line 2
    | _ -> failwith "expected one diagnostic")
